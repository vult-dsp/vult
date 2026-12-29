(*
   The MIT License (MIT)

   Copyright (c) 2014-2024 Leonardo Laguna Ruiz

   Permission is hereby granted, free of charge, to any person obtaining a copy
   of this software and associated documentation files (the "Software"), to deal
   in the Software without restriction, including without limitation the rights
   to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
   copies of the Software, and to permit persons to whom the Software is
   furnished to do so, subject to the following conditions:

   The above copyright notice and this permission notice shall be included in
   all copies or substantial portions of the Software.

   THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
   IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
   FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
   AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
   LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
   OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN
   THE SOFTWARE.
*)

(* Finds code that is valid but that does nothing, never ends or is never reached:

   - matches that forget one value of an enumeration, and cases that repeat another
   - statements after a return
   - loops whose condition cannot change, and functions that always call themselves
   - assignments and results without effect
   - memory variables that are read but not written
   - divisions between integers that lose the decimals just before the result is converted

   Everything except the last one and the unused results is found in the parsed program, so the generic
   functions are checked once. When something is not known, nothing is reported. *)

open Util
open Pparser
open Syntax
module Set = Maps.Set

(* {1 Traversal} *)

let children (s : stmt) : stmt list =
  match s.s with
  | SStmtBlock stmts ->
      stmts
  | SStmtIf (_, then_, else_) ->
      then_ :: Option.to_list else_
  | SStmtWhile (_, body) | SStmtIter {body; _} ->
      [body]
  | SStmtMatch {first_case; other_cases; _} ->
      CCList.map snd (first_case :: other_cases)
  | SStmtError | SStmtVal _ | SStmtMem _ | SStmtBind _ | SStmtReturn _ ->
      []

(* The results of the function for the statement and all the ones inside it *)
let concatMap (f : stmt -> 'a list) (s : stmt) : 'a list =
  let rec add acc s = CCList.fold_left add (CCList.rev_append (f s) acc) (children s) in
  CCList.rev (add [] s)

let rec withoutGroup (e : exp) : exp = match e.e with SEGroup e -> withoutGroup e | _ -> e

let subexpressions (e : exp) : exp list =
  match e.e with
  | SEBool _ | SEInt _ | SEReal _ | SEFixed _ | SEString _ | SEId _ | SETypeIntrinsic _ ->
      []
  | SEUnOp (_, e) | SEGroup e | SEMember (e, _) ->
      [e]
  | SEIndex {e; index} ->
      [e; index]
  | SEOp (_, e1, e2) ->
      [e1; e2]
  | SEIf {cond; then_; else_} ->
      [cond; then_; else_]
  | SEArray elems | SETuple elems ->
      elems
  | SECall {instance; args; _} ->
      Option.to_list (Option.bind instance snd) @ args
  | SERecord {elems; _} ->
      CCList.map snd elems

let rec indicesOf (l : lexp) : exp list =
  match l.l with
  | SLWild | SLId _ ->
      []
  | SLMember (l, _) | SLGroup l ->
      indicesOf l
  | SLIndex {e; index} ->
      index :: indicesOf e
  | SLTuple elems ->
      CCList.concat_map indicesOf elems

(* The expressions evaluated by the statement itself *)
let expressions (s : stmt) : exp list =
  match s.s with
  | SStmtVal (_, e) | SStmtMem (_, e, _) ->
      Option.to_list e
  | SStmtBind (l, e) ->
      e :: indicesOf l
  | SStmtReturn e | SStmtIf (e, _, _) | SStmtWhile (e, _) | SStmtIter {value= e; _} | SStmtMatch {e; _} ->
      [e]
  | SStmtError | SStmtBlock _ ->
      []

let rec root (e : exp) : string option =
  match e.e with SEId name -> Some name | SEMember (e, _) | SEIndex {e; _} | SEGroup e -> root e | _ -> None

(* The variables that a call can change: its instance and the ones given as arguments *)
let givenToCalls (e : exp) : string list =
  let given (e : exp) =
    match e.e with
    | SECall {path= {id; n= None; _}; _} when Builtin.is_pure_name id ->
        []
    | SECall {instance; args; _} ->
        Option.to_list (Option.map fst instance) @ CCList.filter_map root args
    | _ ->
        []
  in
  let rec add acc e = CCList.fold_left add (CCList.rev_append (given e) acc) (subexpressions e) in
  add [] e

let readBy (e : exp) : string list =
  CCList.filter_map (fun (p : path) -> if Option.is_none p.n then Some p.id else None) (Mentions.inExp e)

let changedBy (s : stmt) : string list =
  let written = match s.s with SStmtBind (l, _) -> Mentions.writtenNames l | _ -> [] in
  written @ CCList.concat_map givenToCalls (expressions s)

(* {1 Matches} *)

(* The same text for the patterns that accept the same values *)
let rec patternKey (p : pattern) : string =
  match p.p with
  | SPWild ->
      "_"
  | SPBool value ->
      string_of_bool value
  | SPInt n ->
      Option.fold ~none:n ~some:string_of_int (int_of_string_opt n)
  | SPReal n ->
      Option.fold ~none:n ~some:(Printf.sprintf "%h") (float_of_string_opt n)
  | SPFixed n ->
      n ^ "x"
  | SPString s ->
      Printf.sprintf "%S" s
  | SPId id ->
      id
  | SPTuple elems ->
      "(" ^ String.concat "," (CCList.map patternKey elems) ^ ")"
  | SPGroup p ->
      patternKey p
  | SPMember (p, id) ->
      patternKey p ^ "." ^ id

let checkRepeatedCases (patterns : pattern list) : Error.warning list =
  let check seen (p : pattern) =
    let key = patternKey p in
    if Set.mem key seen || Set.mem "_" seen then
      let msg = "This case is never used: a previous one accepts the same values." in
      (seen, [Error.makeWarning RepeatedCase msg p.loc])
    else (Set.add key seen, [])
  in
  CCList.fold_left_map check Set.empty patterns |> snd |> CCList.concat

(* The only value without a case, if all the cases are values of the same enumeration. When there are more, the
   match is probably choosing the ones that need something. *)
let forgottenValue (context : Returns.context) (patterns : pattern list) : string option =
  match CCList.map Returns.enumValue patterns |> CCOption.sequence_l with
  | None | Some ([] | [_]) ->
      None
  | Some (first :: _ as values) -> (
      let handled = Set.of_list (CCList.map (fun (value : path) -> value.id) values) in
      let missing names =
        let names = Set.of_list names in
        if Set.subset handled names then Some (Set.elements (Set.diff names handled)) else None
      in
      (* When the type is not known, it can be any of the enumerations with these names *)
      match CCList.filter_map missing (Returns.enumerationsWith context first) with
      | [[name]] ->
          Some name
      | _ ->
          None )

let checkMatch (context : Returns.context) (s : stmt) : Error.warning list =
  match s.s with
  | SStmtMatch {e; first_case; other_cases} -> (
      let patterns = CCList.map fst (first_case :: other_cases) in
      let repeated = checkRepeatedCases patterns in
      match forgottenValue context patterns with
      | None ->
          repeated
      | Some name ->
          let advice = Error.advice "Add a case for it, or '_ -> {}' if there is nothing to do." in
          let msg = Printf.sprintf "This match does nothing when the value is '%s'" name in
          Error.makeWarning ~advice IncompleteMatch msg e.loc :: repeated )
  | _ ->
      []

(* {1 Statements that are never reached} *)

(* A return after a match that covers all the values is accepted, since it protects from new values *)
let checkUnreachable (context : Returns.context) (s : stmt) : Error.warning list =
  let rec check (stmts : stmt list) =
    match stmts with
    | {s= SStmtMatch _; _} :: rest ->
        check rest
    | first :: next :: _ when Returns.isGuaranteed context first ->
        [Error.makeWarning Unreachable "This code is never reached." next.loc]
    | _ :: rest ->
        check rest
    | [] ->
        []
  in
  match s.s with SStmtBlock stmts -> check stmts | _ -> []

(* {1 Loops and recursion that do not end} *)

let rec onlyReadsVariables (e : exp) : bool =
  let isSimple =
    match e.e with
    | SECall {instance= None; path= {id; n= None; _}; _} ->
        Builtin.is_pure_name id
    | SECall _ | SEMember _ | SEIndex _ ->
        false
    | _ ->
        true
  in
  isSimple && CCList.for_all onlyReadsVariables (subexpressions e)

(* [memory] has the variables that any function of the chain can change *)
let checkLoop (memory : Set.t) (s : stmt) : Error.warning list =
  match s.s with
  | SStmtWhile (cond, body) when onlyReadsVariables cond && not (Returns.contains body) ->
      let read = Set.of_list (readBy cond) in
      let changed = Set.union memory (Set.of_list (concatMap changedBy body)) in
      if Set.is_empty read || not (Set.disjoint read changed) then []
      else
        let msg = "The loop does not change this condition, so it never ends once it starts." in
        [Error.makeWarning EndlessLoop msg cond.loc]
  | _ ->
      []

(* The ways to leave a statement without having called the function *)
type paths = {returns: bool; continues: bool}

let called : paths = {returns= false; continues= false}

let next : paths = {returns= false; continues= true}

let either (a : paths) (b : paths) : paths = {returns= a.returns || b.returns; continues= a.continues || b.continues}

(* Whether evaluating the expression always calls the function *)
let rec alwaysCalls (name : string) (e : exp) : bool =
  let calls = alwaysCalls name in
  match e.e with
  | SECall {path= {id; n= None; _}; _} when String.equal id name ->
      true
  | SEOp (("&&" | "||"), e, _) ->
      calls e
  | SEIf {cond; then_; else_} ->
      calls cond || (calls then_ && calls else_)
  | _ ->
      CCList.exists calls (subexpressions e)

let rec pathsWithoutCall (context : Returns.context) (name : string) (s : stmt) : paths =
  let paths = pathsWithoutCall context name in
  if CCList.exists (alwaysCalls name) (expressions s) then called
  else
    match s.s with
    | SStmtReturn _ ->
        {returns= true; continues= false}
    | SStmtBlock stmts ->
        let add before s = if before.continues then either {before with continues= false} (paths s) else before in
        CCList.fold_left add next stmts
    | SStmtIf (_, then_, else_) ->
        either (paths then_) (Option.fold ~none:next ~some:paths else_)
    (* A loop that never ends is not a problem of the recursion *)
    | SStmtWhile (cond, _) when Returns.isTrue cond ->
        {returns= true; continues= false}
    | SStmtWhile (_, body) | SStmtIter {body; _} ->
        either next (paths body)
    | SStmtMatch {first_case; other_cases; _} ->
        let patterns, cases = CCList.split (first_case :: other_cases) in
        let start = if Returns.isExhaustive context patterns then called else next in
        CCList.fold_left (fun acc s -> either acc (paths s)) start cases
    | SStmtError | SStmtVal _ | SStmtMem _ | SStmtBind _ ->
        next

let checkRecursion (context : Returns.context) (def : function_def) : Error.warning list =
  let {returns; continues} = pathsWithoutCall context def.name def.body in
  (* The name can also refer to the builtin function *)
  if returns || continues || Option.is_some (Builtin.of_name def.name) then []
  else
    let msg = Printf.sprintf "The function '%s' always calls itself, so it never ends." def.name in
    [Error.makeWarning EndlessRecursion msg def.loc]

(* {1 Assignments without effect} *)

let rec isSamePlace (l : lexp) (e : exp) : bool =
  match (l.l, (withoutGroup e).e) with
  | SLGroup l, _ ->
      isSamePlace l e
  | SLId a, SEId b ->
      String.equal a b
  | SLMember (l, a), SEMember (e, b) ->
      String.equal a b && isSamePlace l e
  | _ ->
      false

let checkAssignment (s : stmt) : Error.warning list =
  match s.s with
  | SStmtBind (l, e) when isSamePlace l e ->
      [Error.makeWarning NoEffect "This assigns a variable to itself, which has no effect." s.loc]
  | _ ->
      []

(* {1 Memory variables} *)

let declaredMemory (s : stmt) : (string * Loc.t * bool) list =
  match s.s with
  | SStmtMem (d, _, tags) ->
      CCList.map (fun (name, loc) -> (name, loc, not (CCList.is_empty tags))) (Mentions.declaredNames d)
  | _ ->
      []

(* The variables that are written but not read are accepted: the program that uses the generated code can read
   them. The ones with attributes can also be written from outside. *)
let checkMemory (chain : function_def list) : Error.warning list =
  let inChain f = CCList.concat_map (fun (def : function_def) -> concatMap f def.body) chain in
  let initialized (s : stmt) =
    match s.s with SStmtMem (d, Some _, _) -> CCList.map fst (Mentions.declaredNames d) | _ -> []
  in
  let declared = inChain declaredMemory in
  let ifDeclared names = if CCList.is_empty declared then Set.empty else Set.of_list (inChain names) in
  let read = ifDeclared (fun s -> CCList.concat_map readBy (expressions s)) in
  let written = ifDeclared (fun s -> initialized s @ changedBy s) in
  let tagged = CCList.filter_map (fun (name, _, tagged) -> if tagged then Some name else None) declared in
  let accepted = Set.union written (Set.of_list tagged) in
  let check seen (name, loc, _) =
    let warnings =
      if Set.mem name read && not (Set.mem name seen) then
        let msg =
          Printf.sprintf "The memory variable '%s' is never written, so it always has its initial value." name
        in
        [Error.makeWarning MemoryUse msg loc]
      else []
    in
    (Set.add name seen, warnings)
  in
  CCList.fold_left_map check accepted declared |> snd |> CCList.concat

(* {1 Declarations} *)

let rec functionChain (def : function_def) : function_def list =
  def :: Option.fold ~none:[] ~some:functionChain def.next

let rec functionBodies ((def, body) : Typed.function_def * Typed.stmt) : Typed.stmt list =
  body :: Option.fold ~none:[] ~some:functionBodies def.next

let typedBodies (s : Typed.top_stmt) : Typed.stmt list =
  match s.top with
  | TopFunction (def, body) ->
      functionBodies (def, body)
  | TopExternal _ | TopType _ | TopAlias _ | TopEnum _ | TopConstant _ | TopGenericPlaceholder _ ->
      []

let checkDeclaration (env : Env.env) (s : top_stmt) (typed : Typed.top_stmt list) : Error.warning list =
  match s.top with
  | STopFunction def ->
      let chain = functionChain def in
      let context = Returns.afterTyping env (CCList.concat_map typedBodies typed) in
      let memory =
        CCList.concat_map (fun (def : function_def) -> concatMap declaredMemory def.body) chain
        |> CCList.map (fun (name, _, _) -> name)
        |> Set.of_list
      in
      let checkStatement s =
        checkMatch context s @ checkUnreachable context s @ checkLoop memory s @ checkAssignment s
      in
      let checkFunction (def : function_def) = checkRecursion context def @ concatMap checkStatement def.body in
      checkMemory chain @ CCList.concat_map checkFunction chain
  | STopExternal _ | STopType _ | STopEnum _ | STopConstant _ | STopError ->
      []

(* {1 Checks that need the types} *)

let isType (names : string list) (t : Typed.type_) : bool =
  match t.tx with TEId {id; n= None; _} -> CCList.mem ~eq:String.equal id names | _ -> false

let isScalar = isType ["int"; "int16"; "real"; "fix16"; "bool"; "string"]

(* Whether the expression only computes a value. [pure] has the functions that only do that. *)
let rec isPure (pure : Set.t) (e : Typed.exp) : bool =
  let isPureCall =
    match e.e with
    | ECall {path= {id; n= None; _}; _} ->
        Builtin.is_pure_name id
    | ECall {path; _} ->
        Set.mem (Typed.pathString path) pure
    | EGenCall _ | EGenCompanionCall _ ->
        false
    | _ ->
        true
  in
  isPureCall && fst (Typed.foldMapExpChildren (fun acc e -> (acc && isPure pure e, e)) true e)

(* The functions without memory whose arguments are values can only change their own variables *)
let isPureFunction (pure : Set.t) ((def, body) : Typed.function_def * Typed.stmt) : bool =
  let exp acc e = (acc && isPure pure e, e) in
  let rec lexp acc l = Typed.foldMapLexpChildren ~exp ~lexp acc l in
  let rec stmt acc s = Typed.foldMapStmtChildren ~exp ~lexp ~stmt acc s in
  CCList.for_all (fun (arg : Typed.arg) -> isScalar arg.t) def.args && isScalar (snd def.t) && fst (stmt true body)

let checkDiscarded (pure : Set.t) (s : Typed.stmt) : Error.warning list =
  match s.s with
  (* A result that is assigned to '_' is discarded on purpose. The other ones have the location of the call. *)
  | StmtBind ({l= LWild; loc; _}, e) when Loc.isSameLoc loc e.loc && isScalar e.t && isPure pure e ->
      [Error.makeWarning NoEffect "The result is not used and computing it has no other effect." e.loc]
  | _ ->
      []

let checkDivision (e : Typed.exp) : Error.warning list =
  match e.e with
  | ECall {path= {id= ("real" | "fix16") as name; n= None; _}; args= [({e= EOp ("/", a, b); _} as division)]; _}
    when isType ["int"] a.t && isType ["int"] b.t ->
      let msg = Printf.sprintf "This division is between integers, so the decimals are lost before '%s'" name in
      let advice = Error.advice "Convert the operands instead of the result." in
      [Error.makeWarning ~advice IntegerDivision msg division.loc]
  | _ ->
      []

let checkBody (pure : Set.t) (body : Typed.stmt) : Error.warning list =
  let rec exp acc (e : Typed.exp) = Typed.foldMapExpChildren exp (checkDivision e @ acc) e in
  let rec lexp acc (l : Typed.lexp) = Typed.foldMapLexpChildren ~exp ~lexp acc l in
  let rec stmt acc (s : Typed.stmt) = Typed.foldMapStmtChildren ~exp ~lexp ~stmt (checkDiscarded pure s @ acc) s in
  fst (stmt [] body)

let checkProgram (stmts : Typed.top_stmt list) : Error.warning list =
  let rec checkFunction (pure, warnings) ((def, body) : Typed.function_def * Typed.stmt) =
    let warnings = checkBody pure body @ warnings in
    let pure = if isPureFunction pure (def, body) then Set.add (Typed.pathString def.name) pure else pure in
    Option.fold ~none:(pure, warnings) ~some:(checkFunction (pure, warnings)) def.next
  in
  let check acc (s : Typed.top_stmt) =
    match s.top with
    | TopFunction (def, body) ->
        checkFunction acc (def, body)
    | TopExternal _ | TopType _ | TopAlias _ | TopEnum _ | TopConstant _ | TopGenericPlaceholder _ ->
        acc
  in
  snd (CCList.fold_left check (Set.empty, []) stmts)
