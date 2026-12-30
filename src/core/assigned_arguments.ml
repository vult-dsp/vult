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

(* An element that is a record or another array is stored in the array of the caller, and the stage [Copies], which runs
   later, duplicates it when it is needed. It is also assigned one by one when it can be another argument. *)

open Prog
module Map = Util.Maps.Map
module Set = Util.Maps.Set

(* C++ and Zig copy the value to the variable that the argument refers to *)
let assignsReferences (code : Util.Args.code) : bool =
  match code with CppCode | ZigCode -> false | NoCode | JSCode | LuaCode | JavaCode | JuliaCode | PythonCode -> true

let isReference (t : type_) : bool =
  match t.t with
  | TArray _ | TStruct _ | TList _ ->
      true
  | TVoid _ | TInt | TInt16 | TReal | TString | TBool | TFix16 | TTuple _ | TEmptyType ->
      false

type env =
  { members: member list Map.t  (** of each type *)
  ; aliases: Aliases.t
  ; arguments: Set.t  (** the ones that are references *) }

let rec expOfLexp (l : lexp) : exp option =
  let of_part build = Option.map (fun e -> {e= build e; t= l.t; loc= l.loc}) in
  match l.l with
  | LId name ->
      Some (C.eid ~loc:l.loc name l.t)
  | LMember (base, name) ->
      of_part (fun e -> EMember (e, name)) (expOfLexp base)
  | LIndex {e; index} ->
      of_part (fun e -> EIndex {e; index}) (expOfLexp e)
  | LWild | LTuple _ ->
      None

(* Whether the assignment has to change the elements, since other variable can refer to the same array or record *)
let isShared (env : env) (l : lexp) : bool =
  match l.l with
  | LId name ->
      Set.mem name env.arguments
  | LMember _ | LIndex _ ->
      isReference l.t
      && Option.bind (expOfLexp l) Effects.Place.of_exp
         |> Option.fold ~none:false ~some:(Aliases.isPartOfAnother env.aliases)
  | LWild | LTuple _ ->
      false

(* Computes the value before any element is changed, since it can use them: 'a = [a[1], a[0]]'. A variable does not
   need it, because each of its elements is only used for the same one of the argument, except in the lists, which are
   cleared first and can be the same variable. *)
let evaluate (next : int) (e : exp) : int * stmt list * exp =
  match (e.e, e.t.t) with
  | EId _, (TArray _ | TStruct _) ->
      (next, [], e)
  | _ ->
      let name = "_arg_temp_" ^ string_of_int next in
      (next + 1, [{s= StmtDecl (C.did ~loc:e.loc name e.t, Some e); loc= e.loc}], C.eid ~loc:e.loc name e.t)

(* Runs [body] with each index that is less than [size] *)
let forEachIndex (next : int) ~(loc : Util.Loc.t) (size : exp) (body : exp -> stmt) : int * stmt list =
  let name = "_arg_index_" ^ string_of_int next in
  let index = C.eid ~loc name C.int_t in
  let advance = C.sbind ~loc (C.lid ~loc name C.int_t) (C.eadd ~loc index (C.eint ~loc 1)) in
  ( next + 1
  , [ {s= StmtDecl (C.did ~loc name C.int_t, Some (C.eint ~loc 0)); loc}
    ; {s= StmtWhile (C.elt ~loc index size, {s= StmtBlock [body index; advance]; loc}); loc} ] )

let assignElements (next : int) (l : lexp) (value : exp) (size : int) (t : type_) : int * stmt list =
  let loc = value.loc in
  forEachIndex next ~loc (C.eint ~loc size) (fun index ->
      C.sbind ~loc (C.lindex ~loc l index t) (C.eindex ~loc value index t) )

let assignList (next : int) (list : exp) (value : exp) (t : type_) : int * stmt list =
  let loc = value.loc in
  let call path args = C.sbind_wild ~loc (C.ecall ~loc path args C.void_t) in
  let next, append =
    forEachIndex next ~loc (C.ecall ~loc "list_size" [value] C.int_t) (fun index ->
        call "list_append" [list; C.ecall ~loc "list_get" [value; index] t] )
  in
  (next, call "list_clear" [list] :: append)

let assignMembers (l : lexp) (value : exp) (members : member list) : stmt list =
  let loc = value.loc in
  CCList.map (fun (name, t, _, _) -> C.sbind ~loc (C.lmember ~loc l name t) (C.emember ~loc value name t)) members

(* Computes the indices only once *)
let rec evaluateIndices (next : int) (l : lexp) : int * stmt list * lexp =
  match l.l with
  | LMember (base, name) ->
      let next, before, base = evaluateIndices next base in
      (next, before, {l with l= LMember (base, name)})
  | LIndex {e; index= {e= EInt _ | EId _; _} as index} ->
      let next, before, e = evaluateIndices next e in
      (next, before, {l with l= LIndex {e; index}})
  | LIndex {e; index} ->
      let next, before, e = evaluateIndices next e in
      let next, before_index, index = evaluate next index in
      (next, before @ before_index, {l with l= LIndex {e; index}})
  | LId _ | LWild | LTuple _ ->
      (next, [], l)

let assign (env : env) (next : int) (l : lexp) (e : exp) : int * stmt list =
  let next, before_index, l = evaluateIndices next l in
  let next, before, value = evaluate next e in
  let next, stmts =
    match (e.t.t, expOfLexp l) with
    | TArray (size, t), _ ->
        assignElements next l value size t
    | TList t, Some list ->
        assignList next list value t
    | TStruct {path; members}, _ ->
        (next, assignMembers l value (Map.get_or ~default:members path env.members))
    (* They are not references *)
    | (TVoid _ | TInt | TInt16 | TReal | TString | TBool | TFix16 | TTuple _ | TEmptyType | TList _), _ ->
        (next, [C.sbind ~loc:e.loc l value])
  in
  (next, before_index @ before @ stmts)

(* [next] is the number of the next variable *)
let rec stmt (env : env) (next : int) (s : stmt) : int * stmt =
  match s.s with
  | StmtBind ({l= LId name; _}, {e= EId source; _}) when String.equal name source && Set.mem name env.arguments ->
      (next, {s with s= StmtBlock []})
  | StmtBind (l, e) when isShared env l ->
      let next, stmts = assign env next l e in
      (* the elements can be shared too *)
      let next, stmts = CCList.fold_left_map (stmt env) next stmts in
      (next, {s with s= StmtBlock stmts})
  | StmtDecl _ | StmtBind _ | StmtReturn _ ->
      (next, s)
  | StmtBlock stmts ->
      let next, stmts = CCList.fold_left_map (stmt env) next stmts in
      (next, {s with s= StmtBlock stmts})
  | StmtIf (cond, then_, else_) ->
      let next, then_ = stmt env next then_ in
      let next, else_ = option env next else_ in
      (next, {s with s= StmtIf (cond, then_, else_)})
  | StmtWhile (cond, body) ->
      let next, body = stmt env next body in
      (next, {s with s= StmtWhile (cond, body)})
  | StmtSwitch (e, cases, default) ->
      let case next (value, body) =
        let next, body = stmt env next body in
        (next, (value, body))
      in
      let next, cases = CCList.fold_left_map case next cases in
      let next, default = option env next default in
      (next, {s with s= StmtSwitch (e, cases, default)})

and option (env : env) (next : int) (s : stmt option) : int * stmt option =
  match s with
  | None ->
      (next, None)
  | Some s ->
      let next, s = stmt env next s in
      (next, Some s)

let collectMembers (prog : prog) : member list Map.t =
  CCList.fold_left
    (fun acc (top : top_stmt) ->
      match top.top with
      | TopType {path; members} ->
          Map.add path members acc
      | TopFunction _ | TopExternal _ | TopAlias _ | TopConstant _ ->
          acc )
    Map.empty prog

let run (args : Util.Args.args) (prog : prog) : prog =
  if not (assignsReferences args.code) then prog
  else
    let members = collectMembers prog in
    let aliases = Aliases.ofProgram prog in
    CCList.map
      (fun (top : top_stmt) ->
        match top.top with
        | TopFunction (def, body) ->
            let references = CCList.filter (fun (param : param) -> isReference param.t) def.args in
            let arguments = Set.of_list (CCList.map (fun (param : param) -> param.name) references) in
            if Set.is_empty arguments then top
            else
              let _, body = stmt {members; aliases= Aliases.inFunction aliases def; arguments} 0 body in
              {top with top= TopFunction (def, body)}
        | TopExternal _ | TopType _ | TopAlias _ | TopConstant _ ->
            top )
      prog
