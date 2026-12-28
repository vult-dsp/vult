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

(* Whether the pattern matches any value *)
let rec isIrrefutable (p : pattern) : bool =
  match p.p with
  | SPWild ->
      true
  | SPGroup p ->
      isIrrefutable p
  | SPTuple patterns ->
      CCList.for_all isIrrefutable patterns
  | SPBool _ | SPInt _ | SPReal _ | SPFixed _ | SPString _ | SPId _ | SPMember _ ->
      false

(* The value of an enumeration that the pattern matches *)
let rec enumValue (p : pattern) : path option =
  match p.p with
  | SPGroup p ->
      enumValue p
  | SPId id ->
      Some {id; n= None; loc= p.loc}
  | SPMember ({p= SPId module_name; _}, id) ->
      Some {id; n= Some module_name; loc= p.loc}
  | SPMember _ | SPWild | SPBool _ | SPInt _ | SPReal _ | SPFixed _ | SPString _ | SPTuple _ ->
      None

(* Whether the patterns include all the values of an enumeration *)
let coversEnum (env : Env.env) (patterns : pattern list) : bool =
  let names = CCList.filter_map enumValue patterns in
  let isNamed name = CCList.exists (fun (p : path) -> String.equal p.id name) names in
  let isCovered (value : Env.enum_value) =
    match Env.findTypeOf env value.enum_path with
    | Some {descr= Enum members; _} ->
        Env.Map.fold (fun name _ covered -> covered && isNamed name) true members
    | Some {descr= Simple | Record _ | Alias _; _} | None ->
        false
  in
  match CCList.find_map (Env.findEnumOf env) names with
  | Some (first, others) ->
      CCList.exists isCovered (first :: others)
  | None ->
      false

let coversBool (patterns : pattern list) : bool =
  let rec bool (p : pattern) = match p.p with SPGroup p -> bool p | SPBool value -> Some value | _ -> None in
  let values = CCList.filter_map bool patterns in
  CCList.mem true values && CCList.mem false values

let isExhaustive (env : Env.env) (patterns : pattern list) : bool =
  CCList.exists isIrrefutable patterns || coversBool patterns || coversEnum env patterns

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
