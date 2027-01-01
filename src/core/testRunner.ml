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

(* Runs the functions tagged with @[test] (see UnitTest) in the interpreter *)

open Util

(* The name in the form used by the code and by -eval *)
let displayName (path : Typed.path) : string =
  match path.n with Some module_name -> module_name ^ "." ^ path.id | None -> path.id

(* The reason why the value is not the expected one, if it is not *)
let compareWith (expectation : UnitTest.expectation) (value : Interpreter.dvalue) : string option =
  let failed expected = Some (Printf.sprintf "expected %s but got %s" expected (Interpreter.printDvalue value)) in
  let require condition expected = if condition then None else failed expected in
  match (expectation, value) with
  | IsTrue, DBool result ->
      require result "true"
  | EqualsBool expected, DBool result ->
      require (Bool.equal expected result) (string_of_bool expected)
  | EqualsInt expected, (DInt result | DInt16 result) ->
      require (Int.equal expected result) (string_of_int expected)
  | EqualsString expected, DString result ->
      require (String.equal expected result) ("\"" ^ expected ^ "\"")
  | EqualsReal {expected; tolerance}, DReal result ->
      (* Written so that NaN does not pass *)
      require
        (Float.abs (result -. expected) <= tolerance)
        (Printf.sprintf "%s (tolerance %g)" (string_of_float expected) tolerance)
  | (IsTrue | EqualsBool _ | EqualsInt _ | EqualsString _ | EqualsReal _), _ ->
      failed "a value of the same type as 'expected'"

(** The program that runs the tests, and the slower one that finds the place of the problems *)
type programs = {fast: Interpreter.iprog; traced: Interpreter.iprog Lazy.t}

(* An error during the execution is a failure of the test *)
let findFailure (args : Args.args) (program : Interpreter.iprog) (test : UnitTest.test) : string option =
  match Interpreter.callEntryPoint args program (Toprog.path test.path) with
  | value ->
      compareWith test.expectation value
  | exception Interpreter.Runtime_error failure ->
      Some ("runtime error: " ^ Interpreter.describeFailure failure)
  | exception Stack_overflow ->
      Some "runtime error: too many nested calls"

let addNanOrigin (origin : Interpreter.nan_origin option) (failure : string) : string =
  Option.fold ~none:failure ~some:(fun origin -> failure ^ ". " ^ Interpreter.describeNan origin) origin

(** Runs a test with a new state. When there is a problem it runs again in the traced program, which keeps the findings. *)
let run (args : Args.args) ({fast; traced} : programs) (test : UnitTest.test) : Args.test_result =
  let random = Random.get_state () in
  let runTraced () =
    let traced = Lazy.force traced in
    Random.set_state random ;
    let failure = findFailure args traced test in
    Option.map (addNanOrigin (Interpreter.takeNanOrigin traced)) failure
  in
  let failure =
    match (findFailure args fast test, Interpreter.takeFindings fast) with
    | None, [] ->
        None
    (* The traced program has more nested calls, so it can reach their limit *)
    | None, _ :: _ ->
        let _ : string option = runTraced () in
        None
    | Some failure, _ ->
        Some (Option.value ~default:failure (runTraced ()))
  in
  {test= displayName test.path; loc= test.loc; failure}
