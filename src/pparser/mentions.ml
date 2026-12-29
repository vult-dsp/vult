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

(* The names used by the parts of a parsed program. A name of the form 'Module.name' is a path with a
   module, and any other name can belong to a variable or to a declaration of the current module. *)

open Syntax

let inOption (f : 'a -> path list) (o : 'a option) : path list = match o with Some x -> f x | None -> []

let rec inType (t : type_) : path list =
  match t.t with
  | STId path ->
      [path]
  | STComposed (_, elems) ->
      CCList.concat_map inType elems
  | STUnbound | STGenericType _ | STSize _ ->
      []

(* The names are added to a list in reverse order, so the time does not depend on the depth of the expression *)
let rec addExp (acc : path list) (e : exp) : path list =
  match e.e with
  | SEId id ->
      {id; n= None; loc= e.loc} :: acc
  | SEBool _ | SEInt _ | SEReal _ | SEFixed _ | SEString _ | SETypeIntrinsic _ ->
      acc
  | SEMember (({e= SEId module_name; _} as e1), id) when startsUppercase module_name ->
      addExp ({id; n= Some module_name; loc= e.loc} :: acc) e1
  | SEUnOp (_, e) | SEGroup e | SEMember (e, _) ->
      addExp acc e
  | SEIndex {e; index} ->
      addExp (addExp acc e) index
  | SEOp (_, e1, e2) ->
      addExp (addExp acc e1) e2
  | SEIf {cond; then_; else_} ->
      addExp (addExp (addExp acc cond) then_) else_
  | SEArray elems | SETuple elems ->
      CCList.fold_left addExp acc elems
  | SECall {instance; path; args} ->
      let index = Option.bind instance snd in
      CCList.fold_left addExp (path :: acc) (Option.to_list index @ args)
  | SERecord {path; elems} ->
      CCList.fold_left (fun acc (_, e) -> addExp acc e) (Option.to_list path @ acc) elems

let inExp (e : exp) : path list = CCList.rev (addExp [] e)

let rec inLexp (l : lexp) : path list =
  match l.l with
  | SLWild ->
      []
  | SLId id ->
      [{id; n= None; loc= l.loc}]
  | SLMember (l, _) | SLGroup l ->
      inLexp l
  | SLIndex {e; index} ->
      inLexp e @ inExp index
  | SLTuple elems ->
      CCList.concat_map inLexp elems

(** The variables that are modified, completely or in part, by an assignment to [l] *)
let rec writtenNames (l : lexp) : string list =
  match l.l with
  | SLWild ->
      []
  | SLId id ->
      [id]
  | SLMember (l, _) | SLIndex {e= l; _} | SLGroup l ->
      writtenNames l
  | SLTuple elems ->
      CCList.concat_map writtenNames elems

let rec inDexp (d : dexp) : path list =
  match d.d with
  | SDWild | SDId _ ->
      []
  | SDTuple elems ->
      CCList.concat_map inDexp elems
  | SDGroup d ->
      inDexp d
  | SDTyped (d, t) ->
      inDexp d @ inType t

let rec declaredNames (d : dexp) : (string * Util.Loc.t) list =
  match d.d with
  | SDWild ->
      []
  | SDId (name, _) ->
      [(name, d.loc)]
  | SDTuple elems ->
      CCList.concat_map declaredNames elems
  | SDGroup d | SDTyped (d, _) ->
      declaredNames d

(** The names used by a statement, without the ones in the statements that it contains *)
let inStmt (s : stmt) : path list =
  match s.s with
  | SStmtVal (d, e) | SStmtMem (d, e, _) ->
      inDexp d @ inOption inExp e
  | SStmtBind (l, e) ->
      inLexp l @ inExp e
  | SStmtReturn e | SStmtIf (e, _, _) | SStmtWhile (e, _) | SStmtIter {value= e; _} | SStmtMatch {e; _} ->
      inExp e
  | SStmtError | SStmtBlock _ ->
      []

(** The types used by the arguments and the result of a function *)
let inSignature (args : arg list) (ret : type_ option) : path list =
  CCList.concat_map (fun (_, t, _) -> inOption inType t) args @ inOption inType ret

(** The names that a declaration needs, without the ones in the bodies and companions of functions *)
let inDeclaration (s : top_stmt) : path list =
  match s.top with
  | STopFunction def ->
      inSignature def.args def.t
  | STopExternal (def, _) ->
      inSignature def.args def.t
  | STopType {members; _} ->
      CCList.concat_map (fun (_, t, _, _) -> inType t) members
  | STopConstant (d, e) ->
      inDexp d @ inExp e
  | STopEnum _ | STopError ->
      []

(** The names of a function and its companions *)
let rec functionNames (def : function_def) : string list =
  def.name :: (match def.next with Some next -> functionNames next | None -> [])

(** The names introduced by a declaration *)
let declaredBy (s : top_stmt) : string list =
  match s.top with
  | STopFunction def ->
      functionNames def
  | STopExternal (def, _) ->
      [def.name]
  | STopType {name; _} ->
      [name]
  | STopEnum {name; members} ->
      name :: CCList.map fst members
  | STopConstant (d, _) ->
      CCList.map fst (declaredNames d)
  | STopError ->
      []
