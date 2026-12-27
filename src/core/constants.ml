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

(* The languages initialize the constants before the functions are defined, so the initializer of a
   constant cannot call a function of the program. The interpreter already knows the value of every
   constant; it replaces the initializers that have calls. *)
open Prog
open Util.Maps

let definedFunctions (stmts : prog) : Set.t =
  CCList.fold_left
    (fun acc (s : top_stmt) -> match s.top with TopFunction (def, _) -> Set.add def.name acc | _ -> acc)
    Set.empty stmts

let calls (functions : Set.t) (e : exp) : bool =
  let exp =
    Mapper.make (fun _env state (e : exp) ->
        match e.e with ECall {path; _} when Set.mem path functions -> (Mapper.setData state true, e) | _ -> (state, e) )
  in
  let state, _ = Mapper.exp {Mapper.identity with exp} () (Mapper.defaultState false) e in
  Mapper.getData state

(* The literal for a value. The values without one give None. *)
let rec literal (t : type_) (value : Interpreter.dvalue) : exp option =
  let literals types values = CCList.map2 literal types values |> CCOption.sequence_l in
  match (t.t, value) with
  | TInt, DInt n ->
      Some {(C.eint n) with t}
  | TInt16, (DInt16 n | DInt n) ->
      Some {(C.eint n) with t}
  | TReal, DReal n ->
      Some (C.ereal n)
  | TFix16, DReal n ->
      Some (C.efix16 n)
  | TBool, DBool b ->
      Some (C.ebool b)
  | TString, DString s ->
      Some (C.estring s)
  | TArray (_, elem), DArray values ->
      let elems = CCList.map (literal elem) (Array.to_list values) |> CCOption.sequence_l in
      CCOption.map (fun elems -> {e= EArray elems; t; loc= t.loc}) elems
  | TTuple types, DArray values when List.compare_length_with types (Array.length values) = 0 ->
      CCOption.map (fun elems -> {e= ETuple elems; t; loc= t.loc}) (literals types (Array.to_list values))
  | TStruct {path; members}, DStruct values when List.compare_length_with members (Array.length values) = 0 ->
      let types = CCList.map (fun (_, t, _, _) -> t) members in
      let names = CCList.map (fun (name, _, _, _) -> name) members in
      CCOption.map
        (fun elems -> {e= ERecord {path; elems= CCList.combine names elems}; t; loc= t.loc})
        (literals types (Array.to_list values))
  | _ ->
      None

let evaluate (iprog : Interpreter.iprog) (stmts : prog) : prog =
  let functions = definedFunctions stmts in
  let evaluateStmt (s : top_stmt) =
    match s.top with
    | TopConstant (name, dims, t, e, tags) when calls functions e -> (
      match CCOption.flat_map (literal t) (Interpreter.constantValue iprog name) with
      | Some value ->
          {s with top= TopConstant (name, dims, t, {value with loc= e.loc}, tags)}
      | None ->
          s )
    | _ ->
        s
  in
  CCList.map evaluateStmt stmts
