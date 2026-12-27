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

(* Warnings about code that is valid but that very likely does not do what was intended:

   - attributes that do not exist, which are otherwise ignored
   - memory variables that are reset on every call to the function that updates them
   - constant indices that are out of the range of the array

   The first two only need the parsed program. The last one needs the size of the arrays, so it is
   checked once the types are known. *)

open Util
open Pparser
open Syntax

let warning (loc : Loc.t) (msg : string) : Error.warning = {loc; msg}

(* {1 Attributes} *)

let known_attributes =
  ["init"; "mutable"; "pd"; "pdmessage"; "pdtilde"; "placeholder"; "save"; "table"; "vcv"; "wave"; "wavetable"]

let checkAttribute (tag : Ptags.tag) : Error.warning option =
  match tag.g with
  | (TagId name | TagCall {name; _}) when not (CCList.mem ~eq:String.equal name known_attributes) ->
      let hint =
        match Suggest.nearest name known_attributes with
        | Some near ->
            Suggest.didYouMean near
        | None ->
            "The attributes are: " ^ String.concat ", " known_attributes ^ "."
      in
      Some (warning tag.loc (Printf.sprintf "The attribute '%s' does not exist and it is ignored. %s" name hint))
  | _ ->
      None

let checkAttributes (tags : Ptags.tags) : Error.warning list = CCList.filter_map checkAttribute tags

(* {1 Memory that is reset on every call} *)

(* The statement and all the statements inside it *)
let rec allStatements (s : stmt) : stmt list =
  let children =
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
  in
  s :: CCList.concat_map allStatements children

let rec isLiteral (e : exp) : bool =
  match e.e with
  | SEBool _ | SEInt _ | SEReal _ | SEFixed _ | SEString _ ->
      true
  | SEUnOp (_, e) | SEGroup e ->
      isLiteral e
  | SEArray elems | SETuple elems ->
      CCList.for_all isLiteral elems
  | SERecord {elems; _} ->
      CCList.for_all (fun (_, e) -> isLiteral e) elems
  | SEId _ | SEIndex _ | SECall _ | SEOp _ | SEIf _ | SEMember _ | SETypeIntrinsic _ ->
      false

let rec reads (name : string) (e : exp) : bool =
  match e.e with
  | SEId id ->
      String.equal id name
  | SEBool _ | SEInt _ | SEReal _ | SEFixed _ | SEString _ | SETypeIntrinsic _ ->
      false
  | SEUnOp (_, e) | SEGroup e | SEMember (e, _) ->
      reads name e
  | SEIndex {e; index} ->
      reads name e || reads name index
  | SEOp (_, e1, e2) ->
      reads name e1 || reads name e2
  | SEIf {cond; then_; else_} ->
      CCList.exists (reads name) [cond; then_; else_]
  | SEArray elems | SETuple elems ->
      CCList.exists (reads name) elems
  | SECall {args; instance; _} ->
      let index = Option.bind instance snd in
      CCList.exists (reads name) (Option.to_list index @ args)
  | SERecord {elems; _} ->
      CCList.exists (fun (_, e) -> reads name e) elems

let rec writes (name : string) (l : lexp) : bool =
  match l.l with
  | SLWild ->
      false
  | SLId id ->
      String.equal id name
  | SLMember (l, _) | SLIndex {e= l; _} | SLGroup l ->
      writes name l
  | SLTuple elems ->
      CCList.exists (writes name) elems

let rec declaredNames (d : dexp) : (string * Loc.t) list =
  match d.d with
  | SDWild ->
      []
  | SDId (name, _) ->
      [(name, d.loc)]
  | SDTuple elems ->
      CCList.concat_map declaredNames elems
  | SDGroup d | SDTyped (d, _) ->
      declaredNames d

(* 'mem x = 0;' assigns the value on every call. That is the purpose in the functions that reset the
   state, so it is only reported when the function also computes the next value from the current one. *)
let checkResetMemory (def : function_def) : Error.warning list =
  let statements = allStatements def.body in
  let updates name =
    CCList.exists
      (fun (s : stmt) -> match s.s with SStmtBind (l, e) -> writes name l && reads name e | _ -> false)
      statements
  in
  let report (name, loc) =
    warning loc
      (Printf.sprintf
         "The memory variable '%s' gets this value on every call, so it does not keep its updates. Remove the value \
          (the memory starts at zero), set it in a function tagged with @[init], or use 'val' if it is temporary."
         name )
  in
  let checkStatement (s : stmt) =
    match s.s with
    | SStmtMem (d, Some e, _) when isLiteral e ->
        declaredNames d |> CCList.filter (fun (name, _) -> updates name) |> CCList.map report
    | _ ->
        []
  in
  if Ptags.has def.tags "init" then [] else CCList.concat_map checkStatement statements

(* {1 Declarations} *)

let rec checkFunction (def : function_def) : Error.warning list =
  let memory_tags =
    CCList.concat_map
      (fun (s : stmt) -> match s.s with SStmtMem (_, _, tags) -> tags | _ -> [])
      (allStatements def.body)
  in
  let next = match def.next with Some def -> checkFunction def | None -> [] in
  checkAttributes def.tags @ checkAttributes memory_tags @ checkResetMemory def @ next

(** The warnings of a declaration that can be found without its types *)
let checkDeclaration (s : top_stmt) : Error.warning list =
  match s.top with
  | STopFunction def ->
      checkFunction def
  | STopExternal (def, _) ->
      checkAttributes def.tags
  | STopType {members; _} ->
      CCList.concat_map (fun (_, _, tags, _) -> checkAttributes tags) members
  | STopEnum _ | STopConstant _ | STopError ->
      []

(* {1 Constant indices} *)

let arraySize (subst : Subst.t) (t : Typed.type_) : int option =
  match (Subst.zonk subst t).tx with TEComposed ("array", [_; {tx= TESize size; _}]) -> Some size | _ -> None

let constantIndex (index : Typed.exp) : int option =
  match index.e with EInt n -> Some n | EUnOp ("-", {e= EInt n; _}) -> Some (-n) | _ -> None

let checkIndex (subst : Subst.t) (array_t : Typed.type_) (index : Typed.exp) : Error.warning list =
  match (constantIndex index, arraySize subst array_t) with
  | Some n, Some size when n < 0 || n >= size ->
      let msg = Printf.sprintf "The index %i is out of range: the size of the array is %i." n size in
      [warning index.loc msg]
  | _ ->
      []

(** The constant indices that are out of the range of their arrays *)
let checkIndices (subst : Subst.t) (stmts : Typed.top_stmt list) : Error.warning list =
  let rec exp acc (e : Typed.exp) =
    let acc = match e.e with EIndex {e= array; index} -> checkIndex subst array.t index @ acc | _ -> acc in
    Typed.foldMapExpChildren exp acc e
  in
  let rec lexp acc (l : Typed.lexp) =
    let acc = match l.l with LIndex {e= array; index} -> checkIndex subst array.t index @ acc | _ -> acc in
    Typed.foldMapLexpChildren ~exp ~lexp acc l
  in
  let rec stmt acc (s : Typed.stmt) = Typed.foldMapStmtChildren ~exp ~lexp ~stmt acc s in
  let rec functionDef acc ((def, body) : Typed.function_def * Typed.stmt) =
    let acc, _ = stmt acc body in
    match def.next with Some next -> functionDef acc next | None -> acc
  in
  CCList.fold_left
    (fun acc (s : Typed.top_stmt) ->
      match s.top with
      | TopFunction (def, body) ->
          functionDef acc (def, body)
      | TopConstant (_, _, _, e, _) ->
          fst (exp acc e)
      | TopExternal _ | TopType _ | TopAlias _ | TopEnum _ | TopGenericPlaceholder _ ->
          acc )
    [] stmts
