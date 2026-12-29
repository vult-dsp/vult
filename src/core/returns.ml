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

(* Finds the functions that can end without returning a value. The generated code would return an
   undefined value in C++, and the interpreter a void one. *)

open Pparser
open Syntax

let rec contains (s : stmt) : bool =
  match s.s with
  | SStmtReturn _ ->
      true
  | SStmtBlock stmts ->
      CCList.exists contains stmts
  | SStmtIf (_, then_, else_) ->
      contains then_ || Option.fold ~none:false ~some:contains else_
  | SStmtWhile (_, body) | SStmtIter {body; _} ->
      contains body
  | SStmtMatch {first_case; other_cases; _} ->
      CCList.exists (fun (_, case) -> contains case) (first_case :: other_cases)
  | SStmtError | SStmtVal _ | SStmtMem _ | SStmtBind _ ->
      false

let rec isTrue (e : exp) : bool = match e.e with SEBool value -> value | SEGroup e -> isTrue e | _ -> false

(* {1 Exhaustive patterns}

   The patterns are the rows of a matrix with a column for each value that is matched. The first column is
   removed by taking, for each value it can have, the rows that accept that value. The rows cover all the
   values if some row is left when there are no more columns. *)

let rec withoutGroups (p : pattern) : pattern_d = match p.p with SPGroup p -> withoutGroups p | d -> d

(* The value of an enumeration that the pattern matches *)
let enumValue (p : pattern) : path option =
  match withoutGroups p with
  | SPId id ->
      Some {id; n= None; loc= p.loc}
  | SPMember ({p= SPId module_name; _}, id) ->
      Some {id; n= Some module_name; loc= p.loc}
  | SPGroup _ | SPMember _ | SPWild | SPBool _ | SPInt _ | SPReal _ | SPFixed _ | SPString _ | SPTuple _ ->
      None

let boolValue (p : pattern) : bool option = match withoutGroups p with SPBool value -> Some value | _ -> None

let isWild (p : pattern) : bool = match withoutGroups p with SPWild -> true | _ -> false

let tupleSize (p : pattern) : int option =
  match withoutGroups p with SPTuple elems -> Some (CCList.length elems) | _ -> None

(* The rows whose first pattern accepts a value, without that pattern *)
let accepting (matches : pattern -> bool) (rows : pattern list list) : pattern list list =
  CCList.filter_map
    (function first :: rest when isWild first || matches first -> Some rest | _ :: _ | [] -> None)
    rows

(* The rows with the elements of the tuples in the first column as columns *)
let expandTuples (size : int) (rows : pattern list list) : pattern list list =
  let expand (row : pattern list) =
    match row with
    | [] ->
        None
    | first :: rest -> (
      match withoutGroups first with
      | SPTuple elems ->
          Some (elems @ rest)
      | SPWild ->
          Some (CCList.init size (fun _ -> {first with p= SPWild}) @ rest)
      | _ ->
          None )
  in
  CCList.filter_map expand rows

(* The names of the values of the enumerations that have the value *)
let enumerationsWith (env : Env.env) (value : path) : string list list =
  let names (value : Env.enum_value) =
    match Env.findTypeOf env value.enum_path with
    | Some {descr= Enum members; _} ->
        Some (Env.Map.fold (fun name _ names -> name :: names) [] members)
    | Some {descr= Simple | Record _ | Alias _; _} | None ->
        None
  in
  match Env.findEnumOf env value with Some (first, others) -> CCList.filter_map names (first :: others) | None -> []

(* A value can belong to several enumerations, and its type is not known here. [is_covered] decides from the test
   of each of them. *)
let rec covers ~(is_covered : (string list -> bool) -> string list list -> bool) (env : Env.env)
    (rows : pattern list list) : bool =
  let covers = covers ~is_covered in
  let column = CCList.filter_map CCList.head_opt rows in
  let isNamed name p = Option.fold ~none:false ~some:(fun (v : path) -> String.equal v.id name) (enumValue p) in
  let isBool value p = Option.equal Bool.equal (boolValue p) (Some value) in
  let coversEach tests = CCList.for_all (fun test -> covers env (accepting test rows)) tests in
  match (rows, column) with
  | [], _ ->
      false
  | _ :: _, [] ->
      true
  | _ :: _, _ :: _ -> (
    match (CCList.find_map tupleSize column, CCList.find_map boolValue column, CCList.find_map enumValue column) with
    | Some size, _, _ ->
        covers env (expandTuples size rows)
    | None, Some _, _ ->
        coversEach [isBool true; isBool false]
    | None, None, Some value ->
        covers env (accepting isWild rows)
        || is_covered (fun names -> coversEach (CCList.map isNamed names)) (enumerationsWith env value)
    | None, None, None ->
        covers env (accepting isWild rows) )

let isExhaustive (env : Env.env) (patterns : pattern list) : bool =
  covers ~is_covered:CCList.exists env (CCList.map (fun p -> [p]) patterns)

let isExhaustiveForAnyType (env : Env.env) (patterns : pattern list) : bool =
  let hasSeveral names = CCList.compare_length_with names 1 > 0 in
  let is_covered covers enumerations =
    (not (CCList.is_empty enumerations)) && CCList.for_all (fun names -> hasSeveral names && covers names) enumerations
  in
  covers ~is_covered env (CCList.map (fun p -> [p]) patterns)

(** Whether every path of the statement ends in a return. A loop can run zero times, unless its
    condition is 'true'. *)
let rec isGuaranteed (env : Env.env) (s : stmt) : bool =
  match s.s with
  | SStmtReturn _ ->
      true
  | SStmtBlock stmts ->
      CCList.exists (isGuaranteed env) stmts
  | SStmtIf (cond, then_, _) when isTrue cond ->
      isGuaranteed env then_
  | SStmtIf (_, then_, Some else_) ->
      isGuaranteed env then_ && isGuaranteed env else_
  | SStmtWhile (cond, _) ->
      isTrue cond
  | SStmtMatch {first_case; other_cases; _} ->
      let patterns, cases = CCList.split (first_case :: other_cases) in
      CCList.for_all (isGuaranteed env) cases && isExhaustive env patterns
  | SStmtIf (_, _, None) | SStmtIter _ | SStmtError | SStmtVal _ | SStmtMem _ | SStmtBind _ ->
      false

(** Reports a function that returns a value of type [ret], but not in all its paths *)
let check (env : Env.env) (ret : Typed.type_) (body : stmt) (loc : Util.Loc.t) : unit =
  let returns_unit = match (Subst.walk env.subst ret).tx with TEId {id= "unit"; n= None; _} -> true | _ -> false in
  if (not returns_unit) && contains body && not (isGuaranteed env body) then
    let t = Pla.print (Subst.printType env.subst ret) in
    let advice = Util.Error.advice "Add a return at the end of the function." in
    Util.Error.raiseError ~code:MissingReturn ~advice
      (Printf.sprintf "This function returns a value of type '%s', but it can end without returning one" t)
      loc
