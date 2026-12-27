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

(* Records, arrays, tuples and lists are values: after 'q = p', changing one of them does not change
   the other. Most of the languages (and the interpreter) assign references, so this stage marks with
   a call to [copy] the places where a value has to be duplicated.

   A copy is not needed when:
   - the value is new: a literal or the result of a function,
   - the source is a local variable that is not used again, so the value is moved, or
   - it initializes a variable, and neither the variable nor the source change while it is used. In
     C++ such a variable is a reference.

   The arguments of the functions are always passed by reference. *)
open Prog
open Util.Maps

let copy_name = "copy"

let copy (e : exp) : exp = C.ecall ~loc:e.loc copy_name [e] e.t

let isAggregate (t : type_) : bool =
  match t.t with
  | TArray _ | TList _ | TStruct _ | TTuple _ ->
      true
  | TVoid _ | TInt | TInt16 | TReal | TString | TBool | TFix16 | TEmptyType ->
      false

(* The storage where a value is. All the elements of an array are taken as the same place. *)
module Place = struct
  type step = Member of string | Element | Item of int

  type t = {root: string; steps: step list}

  let add (step : step) (place : t) : t = {place with steps= place.steps @ [step]}

  let rec of_exp (e : exp) : t option =
    match e.e with
    | EId root ->
        Some {root; steps= []}
    | EMember (e, name) ->
        Option.map (add (Member name)) (of_exp e)
    | EIndex {e; _} ->
        Option.map (add Element) (of_exp e)
    | ETMember (e, i) ->
        Option.map (add (Item i)) (of_exp e)
    | ECall {path= "list_get"; args= e :: _} ->
        Option.map (add Element) (of_exp e)
    | EUnit
    | EEmptyValue
    | EBool _
    | EInt _
    | EReal _
    | EFixed _
    | EString _
    | EUnOp _
    | EOp _
    | EArray _
    | ECall _
    | EIf _
    | ETuple _
    | ERecord _ ->
        None

  let rec of_lexp (l : lexp) : t list =
    match l.l with
    | LWild ->
        []
    | LId root ->
        [{root; steps= []}]
    | LMember (l, name) ->
        CCList.map (add (Member name)) (of_lexp l)
    | LIndex {e; _} ->
        CCList.map (add Element) (of_lexp e)
    | LTuple elems ->
        CCList.flat_map of_lexp elems

  let rec overlapping (a : step list) (b : step list) : bool =
    match (a, b) with [], _ | _, [] -> true | a :: a_rest, b :: b_rest -> a = b && overlapping a_rest b_rest

  let overlaps (a : t) (b : t) : bool = String.equal a.root b.root && overlapping a.steps b.steps
end

(* The arguments that each function changes *)
type signatures = bool list Map.t

let changesArgument (signatures : signatures) (path : string) (count : int) : bool list =
  match Map.find_opt path signatures with
  | Some changed when CCList.length changed = count ->
      changed
  | _ ->
      let changes =
        not (Builtin.is_pure_name path || Builtin.is_discardable_name path || String.equal path copy_name)
      in
      CCList.init count (fun _ -> changes)

(* Applies [f] to the expressions of a statement and of the ones nested in it *)
let foldExpressions (f : 'a -> exp -> 'a) (acc : 'a) (s : stmt) : 'a =
  let exp = Mapper.make (fun () state e -> (Mapper.setData state (f (Mapper.getData state) e), e)) in
  let state, _ = Mapper.stmt {Mapper.identity with exp} () (Mapper.defaultState acc) s in
  Mapper.getData state

let changedPlaces (signatures : signatures) (s : stmt) : Place.t list =
  let assigned =
    Analysis.fold_stmt (fun acc (s : stmt) -> match s.s with StmtBind (l, _) -> Place.of_lexp l @ acc | _ -> acc) [] s
  in
  foldExpressions
    (fun acc (e : exp) ->
      match e.e with
      | ECall {path; args} ->
          CCList.combine args (changesArgument signatures path (CCList.length args))
          |> CCList.fold_left
               (fun acc ((arg : exp), changes) ->
                 match Place.of_exp arg with Some place when changes && isAggregate arg.t -> place :: acc | _ -> acc )
               acc
      | _ ->
          acc )
    assigned s

(* A function can call others that are found to change their arguments later, so it is repeated until
   nothing changes. *)
let rec getSignatures (known : signatures) (prog : prog) : signatures =
  let updated =
    CCList.fold_left
      (fun acc (t : top_stmt) ->
        match t.top with
        | TopFunction (def, body) ->
            let roots =
              CCList.fold_left (fun acc (p : Place.t) -> Set.add p.root acc) Set.empty (changedPlaces acc body)
            in
            Map.add def.name (CCList.map (fun (p : param) -> Set.mem p.name roots) def.args) acc
        | TopExternal (def, _) ->
            Map.add def.name (CCList.map (fun _ -> true) def.args) acc
        | TopType _ | TopAlias _ | TopConstant _ ->
            acc )
      known prog
  in
  if Map.equal (CCList.equal Bool.equal) known updated then known else getSignatures updated prog

(* The first pass assumes that the functions do not change their arguments, otherwise the recursive
   ones would never be found to leave them unchanged. *)
let initialSignatures (prog : prog) : signatures =
  CCList.fold_left
    (fun acc (t : top_stmt) ->
      match t.top with
      | TopFunction (def, _) ->
          Map.add def.name (CCList.map (fun _ -> false) def.args) acc
      | TopExternal _ | TopType _ | TopAlias _ | TopConstant _ ->
          acc )
    Map.empty prog

type env =
  { signatures: signatures
  ; locals: Set.t  (** variables declared in the function *)
  ; assignments: int Map.t  (** number of times that each variable is assigned as a whole *)
  ; shared: Place.t Map.t  (** variables that refer to the storage of another *)
  ; live: Set.t  (** variables used after the current statement *) }

let names (s : stmt) : Set.t = Analysis.GetVariables.in_stmts [s]

(* A statement of a block with the information that is needed several times *)
type entry =
  { stmt: stmt
  ; used: Set.t
  ; used_after: Set.t  (** variables used by the statements that follow *)
  ; changed: Place.t list Lazy.t }

let entries (signatures : signatures) (stmts : stmt list) : entry list =
  let add (stmt : stmt) (after, acc) =
    let used = names stmt in
    (Set.union used after, {stmt; used; used_after= after; changed= lazy (changedPlaces signatures stmt)} :: acc)
  in
  snd (CCList.fold_right add stmts (Set.empty, []))

(* The place that holds the value, following the shared variables *)
let resolve (env : env) (place : Place.t) : Place.t =
  match Map.find_opt place.root env.shared with
  | Some source ->
      {source with steps= source.steps @ place.steps}
  | None ->
      place

let isUsedLater (env : env) (root : string) : bool =
  (Set.mem root env.live && not (Map.mem root env.shared))
  || Map.exists (fun name (source : Place.t) -> String.equal source.root root && Set.mem name env.live) env.shared

let countUses (name : string) (s : stmt) : int =
  foldExpressions (fun acc (e : exp) -> match e.e with EId id when String.equal id name -> acc + 1 | _ -> acc) 0 s

(* Whether the storage can be given away in [s] *)
let isMovable (env : env) (s : stmt) (place : Place.t) : bool =
  let source = resolve env place in
  Set.mem source.root env.locals
  && (not (isUsedLater env source.root))
  && countUses place.root s = 1
  && (String.equal source.root place.root || countUses source.root s = 0)

(* The value of an expression that is going to be stored *)
let rec stored (env : env) (s : stmt) (e : exp) : exp =
  let value = stored env s in
  match e.e with
  | EIf {cond; then_; else_} ->
      {e with e= EIf {cond= nested env s cond; then_= value then_; else_= value else_}}
  | EId _ | EMember _ | EIndex _ | ETMember _ | ECall {path= "list_get"; _} -> (
      let e' = nested env s e in
      match Place.of_exp e with Some place when isAggregate e.t && not (isMovable env s place) -> copy e' | _ -> e' )
  | EUnit
  | EEmptyValue
  | EBool _
  | EInt _
  | EReal _
  | EFixed _
  | EString _
  | EUnOp _
  | EOp _
  | EArray _
  | ECall _
  | ETuple _
  | ERecord _ ->
      nested env s e

(* The literals and the lists store the values that they are given *)
and nested (env : env) (s : stmt) (e : exp) : exp =
  let value = stored env s in
  let nested = nested env s in
  match e.e with
  | EUnit | EEmptyValue | EBool _ | EInt _ | EReal _ | EFixed _ | EString _ | EId _ ->
      e
  | EArray elems ->
      {e with e= EArray (CCList.map value elems)}
  | ETuple elems ->
      {e with e= ETuple (CCList.map value elems)}
  | ERecord {path; elems} ->
      {e with e= ERecord {path; elems= CCList.map (fun (n, e) -> (n, value e)) elems}}
  | ECall {path= ("list_append" | "list_insert" | "list_set" | "set") as path; args= l :: args} ->
      {e with e= ECall {path; args= nested l :: CCList.map value args}}
  | ECall {path= "initializeArray"; args} ->
      {e with e= ECall {path= "initializeArray"; args= CCList.map value args}}
  | ECall {path; args} ->
      {e with e= ECall {path; args= CCList.map nested args}}
  | EUnOp (op, e1) ->
      {e with e= EUnOp (op, nested e1)}
  | EOp (op, e1, e2) ->
      {e with e= EOp (op, nested e1, nested e2)}
  | EIndex {e= e1; index} ->
      {e with e= EIndex {e= nested e1; index= nested index}}
  | EIf {cond; then_; else_} ->
      {e with e= EIf {cond= nested cond; then_= nested then_; else_= nested else_}}
  | EMember (e1, m) ->
      {e with e= EMember (nested e1, m)}
  | ETMember (e1, i) ->
      {e with e= ETMember (nested e1, i)}

(* Whether a place is changed while the variable is used *)
let rec isChanged (places : Place.t list) ~(during : string) (rest : entry list) : bool =
  match rest with
  | {used; used_after; changed; _} :: rest when Set.mem during used || Set.mem during used_after ->
      CCList.exists (fun place -> CCList.exists (Place.overlaps place) places) (Lazy.force changed)
      || isChanged places ~during rest
  | _ ->
      false

(* Whether [name] can refer to the storage of its initial value *)
let canShare (env : env) (declared : Set.t) (name : string) (source : Place.t) (rest : entry list) : bool =
  Set.mem name declared
  && Map.get_or ~default:0 name env.assignments = 1
  && (not (String.equal source.root name))
  && not (isChanged [{root= name; steps= []}; source] ~during:name rest)

let rec stmt (env : env) (s : stmt) : stmt =
  match s.s with
  | StmtDecl (_, None) ->
      s
  | StmtDecl (d, Some e) ->
      {s with s= StmtDecl (d, Some (stored env s e))}
  | StmtBind (({l= LWild; _} as l), e) ->
      {s with s= StmtBind (l, nested env s e)}
  | StmtBind (l, e) ->
      {s with s= StmtBind (l, stored env s e)}
  | StmtReturn e ->
      {s with s= StmtReturn (stored {env with live= Set.empty} s e)}
  | StmtBlock stmts ->
      {s with s= StmtBlock (block env stmts)}
  | StmtIf (cond, then_, else_) ->
      {s with s= StmtIf (nested env s cond, stmt env then_, Option.map (stmt env) else_)}
  | StmtWhile (cond, body) ->
      (* the next iteration can use every variable of the loop *)
      let env = {env with live= Set.union env.live (names s)} in
      {s with s= StmtWhile (nested env s cond, stmt env body)}
  | StmtSwitch (e, cases, default) ->
      let cases = CCList.map (fun (e, body) -> (e, stmt env body)) cases in
      {s with s= StmtSwitch (nested env s e, cases, Option.map (stmt env) default)}

(* [declared] has the variables declared in this block *)
and block (env : env) (stmts : stmt list) : stmt list =
  let rec loop env declared stmts =
    match stmts with
    | [] ->
        []
    | {stmt= s; used_after; _} :: rest ->
        let after = {env with live= Set.union env.live used_after} in
        let declared = match s.s with StmtDecl ({d= DId (name, _); _}, _) -> Set.add name declared | _ -> declared in
        let source =
          match s.s with
          | (StmtDecl ({d= DId (name, _); _}, Some e) | StmtBind ({l= LId name; _}, e)) when isAggregate e.t ->
              Place.of_exp e
              |> Option.map (fun place -> (name, resolve env place))
              |> CCOption.filter (fun (name, source) -> canShare env declared name source rest)
          | _ ->
              None
        in
        let s, shared =
          match source with
          | Some (name, source) ->
              (s, Map.add name source env.shared)
          | None ->
              (stmt after s, env.shared)
        in
        s :: loop {env with shared} declared rest
  in
  (* the variables declared in a loop are new in every iteration *)
  let declared_here =
    CCList.fold_left
      (fun acc (s : stmt) -> match s.s with StmtDecl ({d= DId (name, _); _}, _) -> Set.add name acc | _ -> acc)
      Set.empty stmts
  in
  loop {env with live= Set.diff env.live declared_here} Set.empty (entries env.signatures stmts)

let countAssignments (body : stmt) : int Map.t =
  Analysis.fold_stmt
    (fun acc (s : stmt) ->
      match s.s with
      | StmtDecl ({d= DId (name, _); _}, Some _) | StmtBind ({l= LId name; _}, _) ->
          Map.update name (fun n -> Some (1 + CCOption.get_or ~default:0 n)) acc
      | _ ->
          acc )
    Map.empty body

let getLocals (body : stmt) : Set.t =
  Analysis.fold_stmt
    (fun acc (s : stmt) -> match s.s with StmtDecl ({d= DId (name, _); _}, _) -> Set.add name acc | _ -> acc)
    Set.empty body

let run (prog : prog) : prog =
  let signatures = getSignatures (initialSignatures prog) prog in
  CCList.map
    (fun (t : top_stmt) ->
      match t.top with
      | TopFunction (def, body) ->
          let env =
            {signatures; locals= getLocals body; assignments= countAssignments body; shared= Map.empty; live= Set.empty}
          in
          {t with top= TopFunction (def, stmt env body)}
      | TopExternal _ | TopType _ | TopAlias _ | TopConstant _ ->
          t )
    prog
