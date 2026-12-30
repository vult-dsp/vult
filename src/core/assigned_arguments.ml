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

(* Only the first level is assigned one by one: 'a[i] = b[i]' stores the element in the array of the caller even
   when it is a record or another array. The stage [Copies], which runs later, duplicates those that need it. *)

open Prog
module Map = Util.Maps.Map
module Set = Util.Maps.Set

(* C++ and Zig copy the value to the variable that the argument refers to *)
let assignsReferences (code : Util.Args.code) : bool =
  match code with CppCode | ZigCode -> false | NoCode | JSCode | LuaCode | JavaCode | JuliaCode | PythonCode -> true

let isReference (t : type_) : bool =
  match t.t with
  | TArray _ | TStruct _ ->
      true
  | TVoid _ | TInt | TInt16 | TReal | TString | TBool | TFix16 | TList _ | TTuple _ | TEmptyType ->
      false

type env = {members: member list Map.t  (** of each type *); arguments: Set.t  (** not hidden by a local variable *)}

(* Computes the value before any element is changed, since it can use them: 'a = [a[1], a[0]]'. A variable does not
   need it, because each of its elements is only used for the same one of the argument. *)
let evaluate (next : int) (e : exp) : int * stmt list * exp =
  match e.e with
  | EId _ ->
      (next, [], e)
  | _ ->
      let name = "_arg_temp_" ^ string_of_int next in
      (next + 1, [{s= StmtDecl (C.did ~loc:e.loc name e.t, Some e); loc= e.loc}], C.eid ~loc:e.loc name e.t)

let assignElements (next : int) (l : lexp) (value : exp) (size : int) (t : type_) : int * stmt list =
  let loc = value.loc in
  let name = "_arg_index_" ^ string_of_int next in
  let index = C.eid ~loc name C.int_t in
  let element = C.sbind ~loc (C.lindex ~loc l index t) (C.eindex ~loc value index t) in
  let advance = C.sbind ~loc (C.lid ~loc name C.int_t) (C.eadd ~loc index (C.eint ~loc 1)) in
  ( next + 1
  , [ {s= StmtDecl (C.did ~loc name C.int_t, Some (C.eint ~loc 0)); loc}
    ; {s= StmtWhile (C.elt ~loc index (C.eint ~loc size), {s= StmtBlock [element; advance]; loc}); loc} ] )

let assignMembers (l : lexp) (value : exp) (members : member list) : stmt list =
  let loc = value.loc in
  CCList.map (fun (name, t, _, _) -> C.sbind ~loc (C.lmember ~loc l name t) (C.emember ~loc value name t)) members

let assign (env : env) (next : int) (l : lexp) (e : exp) : int * stmt list =
  let next, before, value = evaluate next e in
  let next, stmts =
    match l.t.t with
    | TArray (size, t) ->
        assignElements next l value size t
    | TStruct {path; members} ->
        (next, assignMembers l value (Map.get_or ~default:members path env.members))
    (* They are not references *)
    | TVoid _ | TInt | TInt16 | TReal | TString | TBool | TFix16 | TList _ | TTuple _ | TEmptyType ->
        (next, [C.sbind ~loc:e.loc l value])
  in
  (next, before @ stmts)

(* [next] is the number of the next variable *)
let rec stmt (env : env) (next : int) (s : stmt) : int * stmt =
  match s.s with
  | StmtBind ({l= LId name; _}, {e= EId source; _}) when String.equal name source && Set.mem name env.arguments ->
      (next, {s with s= StmtBlock []})
  | StmtBind (({l= LId name; _} as l), e) when Set.mem name env.arguments ->
      let next, stmts = assign env next l e in
      (next, {s with s= StmtBlock stmts})
  | StmtDecl _ | StmtBind _ | StmtReturn _ ->
      (next, s)
  | StmtBlock stmts ->
      let (_, next), stmts = CCList.fold_left_map blockStmt (env, next) stmts in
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

(* A variable hides the argument with the same name in the rest of the block *)
and blockStmt ((env, next) : env * int) (s : stmt) : (env * int) * stmt =
  let next, s' = stmt env next s in
  match s.s with
  | StmtDecl ({d= DId (name, _); _}, _) ->
      (({env with arguments= Set.remove name env.arguments}, next), s')
  | StmtBind _ | StmtReturn _ | StmtBlock _ | StmtIf _ | StmtWhile _ | StmtSwitch _ ->
      ((env, next), s')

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
    CCList.map
      (fun (top : top_stmt) ->
        match top.top with
        | TopFunction (def, body) ->
            let references = CCList.filter (fun (param : param) -> isReference param.t) def.args in
            let arguments = Set.of_list (CCList.map (fun (param : param) -> param.name) references) in
            if Set.is_empty arguments then top
            else
              let _, body = stmt {members; arguments} 0 body in
              {top with top= TopFunction (def, body)}
        | TopExternal _ | TopType _ | TopAlias _ | TopConstant _ ->
            top )
      prog
