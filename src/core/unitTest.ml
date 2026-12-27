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

(* The functions tagged with @[test]. A test has no arguments and either returns a condition that has
   to be true or, when the tag has an 'expected' value, returns a value that is compared with it:

     fun small() @[test] { return level() < 1.0; }
     fun close() @[test(expected = 0.5, tolerance = 0.001)] { return level(); }

   The tests are run by the interpreter (see TestRunner) and are not part of the generated code. *)

open Util
open Typed
module Tags = Pparser.Ptags

let tag_name = "test"

let default_tolerance = 1e-6

type expectation =
  | IsTrue
  | EqualsReal of {expected: float; tolerance: float}
  | EqualsInt of int
  | EqualsBool of bool
  | EqualsString of string

type test = {path: path; loc: Loc.t; expectation: expectation}

let example = "e.g. 'test' or 'test(expected = 1.0, tolerance = 0.001)'"

let toleranceOf (tag : Tags.tag option) : float =
  match tag with
  | None ->
      default_tolerance
  | Some {g= TagReal value; _} when value >= 0.0 ->
      value
  | Some {loc; _} ->
      Error.raiseError ~code:InvalidTest "The value of 'tolerance' must be a positive real number." loc

let expectationOf (tags : Tags.tags) : expectation =
  let args = Option.value ~default:[] (Tags.getArguments tags tag_name) in
  let find name = CCList.find_map (fun (id, value, _) -> if String.equal id name then Some value else None) args in
  let isKnown (id, _, _) = CCList.mem ~eq:String.equal id ["expected"; "tolerance"] in
  let () =
    match CCList.find_opt (fun arg -> not (isKnown arg)) args with
    | Some (id, _, loc) ->
        Error.raiseError ~code:InvalidTest
          (Printf.sprintf "The attribute 'test' has no parameter '%s', %s." id example)
          loc
    | None ->
        ()
  in
  match (find "expected", find "tolerance") with
  | Some {g= TagReal expected; _}, tolerance ->
      EqualsReal {expected; tolerance= toleranceOf tolerance}
  | _, Some {loc; _} ->
      Error.raiseError ~code:InvalidTest "The parameter 'tolerance' can only be used when 'expected' is a real number."
        loc
  | None, None ->
      IsTrue
  | Some {g= TagInt expected; _}, None ->
      EqualsInt expected
  | Some {g= TagBool expected; _}, None ->
      EqualsBool expected
  | Some {g= TagString expected; _}, None ->
      EqualsString expected
  | Some {g= TagId _ | TagCall _ | TagTypeIntrinsic _; loc}, None ->
      Error.raiseError ~code:InvalidTest "The value of 'expected' must be a number, a boolean or a string." loc

(* The types that a test with the given expectation can return *)
let acceptedTypes (expectation : expectation) : string list =
  match expectation with
  | IsTrue | EqualsBool _ ->
      ["bool"]
  | EqualsReal _ ->
      ["real"; "fix16"]
  | EqualsInt _ ->
      ["int"; "int16"]
  | EqualsString _ ->
      ["string"]

let checkTest (subst : Subst.t) (def : function_def) : unit =
  let expectation = expectationOf def.tags in
  let isContext (arg : arg) = String.equal arg.name Env.context_name in
  let () =
    if not (CCList.for_all isContext def.args) then
      Error.raiseError ~code:InvalidTest "The functions tagged with @[test] cannot have arguments." def.loc
  in
  let accepted = acceptedTypes expectation in
  match (Subst.zonk subst (snd def.t)).tx with
  | TEId {id; n= None; _} when CCList.mem ~eq:String.equal id accepted ->
      ()
  | _ ->
      let returned = Pla.print (Subst.printType subst (snd def.t)) in
      let advice =
        match (expectation, returned) with
        | IsTrue, _ ->
            Some (Error.advice "Add the value to compare with: 'test(expected = ...)'.")
        | EqualsInt n, ("real" | "fix16") ->
            Some (Error.advice (Printf.sprintf "Write the expected value as '%i.0'." n))
        | (EqualsReal _ | EqualsInt _ | EqualsBool _ | EqualsString _), _ ->
            None
      in
      let msg =
        Printf.sprintf "This test should return a value of type '%s' but it returns '%s'"
          (String.concat "' or '" accepted) returned
      in
      Error.raiseError ~code:InvalidTest ?advice msg def.loc

(* The functions tagged as tests, including the companions of other functions *)
let taggedFunctions (stmts : top_stmt list) : function_def list =
  let rec chain (def : function_def) =
    let next = match def.next with Some (next, _) -> chain next | None -> [] in
    if Tags.has def.tags tag_name then def :: next else next
  in
  CCList.concat_map (fun (s : top_stmt) -> match s.top with TopFunction (def, _) -> chain def | _ -> []) stmts

(** Checks the type and the attributes of the tests, raising the errors of all of them *)
let check (subst : Subst.t) (stmts : top_stmt list) : unit =
  let errorsOf def = try checkTest subst def ; [] with Error.Errors errors -> errors in
  match CCList.concat_map errorsOf (taggedFunctions stmts) with [] -> () | errors -> raise (Error.Errors errors)

(** The tests of a typechecked program that are declared in one of the files *)
let find (files : string list) (stmts : top_stmt list) : test list =
  taggedFunctions stmts
  |> CCList.filter (fun (def : function_def) -> CCList.mem ~eq:String.equal (Loc.file def.loc) files)
  |> CCList.map (fun (def : function_def) -> {path= def.name; loc= def.loc; expectation= expectationOf def.tags})

(** Removes the tests from a parsed program *)
let remove (stmts : Pparser.Syntax.top_stmt list) : Pparser.Syntax.top_stmt list =
  let rec keep (def : Pparser.Syntax.function_def) : Pparser.Syntax.function_def option =
    let next = Option.bind def.next keep in
    if Tags.has def.tags tag_name then next else Some {def with next}
  in
  CCList.filter_map
    (fun (s : Pparser.Syntax.top_stmt) ->
      match s.top with
      | STopFunction def ->
          Option.map (fun def -> {s with top= Pparser.Syntax.STopFunction def}) (keep def)
      | STopExternal _ | STopType _ | STopEnum _ | STopConstant _ | STopError ->
          Some s )
    stmts
