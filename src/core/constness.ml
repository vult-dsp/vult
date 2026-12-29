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

(* Marks as constant the arguments and the variables that refer to a value that is not changed.

   What each function changes comes from [Effects]. The stage runs after [Copies], which decides the
   variables that share the storage of another. The variables that are changed can only share the
   storage of a variable that is not used again, which cannot be constant either. *)
open Prog
open Effects
open Util.Maps

(* Joins the declarations with the first value of their variables, as [Tocode] does before generating
   the code: that value initializes the variable instead of changing it *)
let joinInitializers (body : stmt) : stmt =
  let without (used : Set.t) pending = Map.filter (fun name _ -> not (Set.mem name used)) pending in
  let rec stmt pending (s : stmt) =
    match s.s with
    | StmtDecl (({d= DId (name, _); _} as d), None) ->
        (Map.add name d pending, s)
    | StmtBind ({l= LId name; _}, e) -> (
        let pending = without (Analysis.GetVariables.in_exp e) pending in
        match Map.find_opt name pending with
        | Some d ->
            (Map.remove name pending, {s with s= StmtDecl (d, Some e)})
        | None ->
            (pending, s) )
    | StmtDecl (_, Some _) | StmtBind _ ->
        (without (Analysis.GetVariables.in_stmts [s]) pending, s)
    | StmtBlock stmts ->
        let pending, stmts = CCList.fold_left_map stmt pending stmts in
        (pending, {s with s= StmtBlock stmts})
    | StmtReturn _ ->
        (Map.empty, s)
    | StmtIf (cond, then_, else_) ->
        (Map.empty, {s with s= StmtIf (cond, inner then_, Option.map inner else_)})
    | StmtWhile (cond, body) ->
        (Map.empty, {s with s= StmtWhile (cond, inner body)})
    | StmtSwitch (e, cases, default) ->
        let cases = CCList.map (fun (e, body) -> (e, inner body)) cases in
        (Map.empty, {s with s= StmtSwitch (e, cases, Option.map inner default)})
  and inner body = snd (stmt Map.empty body) in
  inner body

(* Adds the variables whose storage is given to a variable that is changed *)
let addSources (body : stmt) (changed : Set.t) : Set.t =
  (* The last declarations are the first ones of the list *)
  let sources =
    Analysis.fold_stmt
      (fun acc (s : stmt) ->
        match s.s with
        | StmtDecl ({d= DId (name, _); _}, Some e) when isAggregate e.t ->
            Option.fold ~none:acc ~some:(fun (source : Place.t) -> (name, source.root) :: acc) (Place.of_exp e)
        | _ ->
            acc )
      [] body
  in
  CCList.fold_left
    (fun changed (name, source) -> if Set.mem name changed then Set.add source changed else changed)
    changed sources

let markDeclarations (changed : Set.t) (body : stmt) : stmt =
  let dexp =
    Mapper.make (fun () state (d : dexp) ->
        match d.d with
        | DId (name, _) when isAggregate d.t && not (Set.mem name changed) ->
            (state, {d with t= {d.t with const= true}})
        | DId _ ->
            (state, d) )
  in
  match snd (Mapper.stmt {Mapper.identity with dexp} () (Mapper.defaultState ()) body) with
  | [body] ->
      body
  | stmts ->
      {body with s= StmtBlock stmts}

let markArgument (changed : Set.t) (arg : param) : param = {arg with const= arg.const || not (Set.mem arg.name changed)}

let run (prog : prog) : prog =
  let signatures = signatures prog in
  CCList.map
    (fun (t : top_stmt) ->
      match t.top with
      | TopFunction (def, body) ->
          let joined = joinInitializers body in
          let changed = addSources joined (changedNames signatures joined) in
          let def = {def with args= CCList.map (markArgument changed) def.args} in
          {t with top= TopFunction (def, markDeclarations changed body)}
      | TopExternal _ | TopType _ | TopAlias _ | TopConstant _ ->
          t )
    prog
