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

(* Answers to syntax that belongs to other languages. The functions are only used once the parser has
   failed, so valid code never depends on them. Every hint is a complete sentence that tells what to
   write in Vult. *)

open Tokens
open Util

(** The Vult type that corresponds to a type name of another language *)
let foreignType (name : string) : string option =
  match name with
  | "float" | "double" | "float32" | "float64" | "f32" | "f64" | "number" ->
      Some "real"
  | "integer" | "uint" | "long" | "short" | "int32" | "uint32" | "i32" | "u32" ->
      Some "int"
  | "boolean" | "Bool" ->
      Some "bool"
  | "str" | "String" ->
      Some "string"
  | "void" ->
      Some "unit"
  | _ ->
      None

(* The type in Vult of a name that is used as a type, either here or in another language *)
let typeNamed (name : string) : string option =
  match name with "real" | "int" | "bool" | "string" | "fix16" -> Some name | _ -> foreignType name

(** Hint for a token found where [expected] was required *)
let unexpectedToken ~(expected : token_enum) (s : Stream.t) : Error.advice option =
  match (Stream.current s, Stream.peekNext s) with
  | {kind= OP; value= "!"; loc}, Some {kind= EQUAL; loc= equal_loc; _} ->
      let fix = Error.replaceWith (Loc.merge loc equal_loc) "<>" in
      Some (Error.advice ~fix "Use '<>' to check that two values are different.")
  | {kind= EQUAL; loc; _}, _ when expected = RPAREN ->
      Some (Error.advice ~fix:(Error.replaceWith loc "==") "Use '==' to compare two values.")
  | {kind= ID; value= name; _}, _ when expected = RPAREN ->
      typeNamed (Stream.previous s).value
      |> Option.map (fun t -> Error.advice (Printf.sprintf "The type is written after the name: '%s : %s'." name t))
  | _ ->
      None

(** Hint for a token that cannot start an expression *)
let expressionStart (token : Stream.token) : Error.advice option =
  match token with {kind= OP; value= "!"; _} -> Some (Error.advice "Use 'not(x)' to negate a condition.") | _ -> None

(* Hints for the operators that modify a variable. [failed] is right after the variable. *)
let updateOperator ~(start : Stream.t) (failed : Stream.t) : Error.advice option =
  (* The variable is only named when it is the whole left side, not in 'a.x += 1' *)
  let name =
    if Stream.location (Stream.skip start) == Stream.location failed then (Stream.current start).value else "x"
  in
  match (Stream.current failed, Stream.peekNext failed) with
  | {kind= OP; value= op; _}, Some {kind= EQUAL; _} when op <> "!" ->
      Some (Error.advice (Printf.sprintf "There is no '%s=' operator. Write '%s = %s %s value;'." op name name op))
  | {kind= OP; value= ("+" | "-") as op; _}, Some {kind= OP; value= next; _} when String.equal op next ->
      Some (Error.advice (Printf.sprintf "There is no '%s%s' operator. Write '%s = %s %s 1;'." op op name name op))
  | _ ->
      None

(** Hint for an invalid statement. [start] is its first token and [failed] the place where the parser
    stopped. *)
let statement ~(start : Stream.t) ~(failed : Stream.t) : Error.advice option =
  match (Stream.current start, Stream.peekNext start) with
  | {kind= ID; value= "let" | "var" | "const" | "auto"; loc}, Some {kind= ID; value= name; _} ->
      let fix = Error.replaceWith loc "val" in
      Some (Error.advice ~fix (Printf.sprintf "Variables are declared with 'val %s = value;'." name))
  | {kind= ID; value= type_name; loc}, Some {kind= ID; value= name; loc= name_loc} ->
      typeNamed type_name
      |> Option.map (fun t ->
          let fix = Error.replaceWith (Loc.merge loc name_loc) (Printf.sprintf "val %s : %s" name t) in
          Error.advice ~fix (Printf.sprintf "Variables are declared with 'val %s : %s = value;'." name t) )
  | {kind= ID; value= "for"; _}, Some {kind= LPAREN; _} ->
      Some (Error.advice "Loops are written 'iter (i, count) { ... }' or 'while (condition) { ... }'.")
  | {kind= ID; value= "switch"; _}, Some {kind= LPAREN; _} ->
      Some (Error.advice "Use 'match (x) { 1 -> { ... } _ -> { ... } }'.")
  | {kind= ARROW; _}, _ ->
      Some (Error.advice "The return type is written after a colon: 'fun name(x : real) : real { ... }'.")
  | _ ->
      updateOperator ~start failed

(** Hint for a token that cannot start a declaration *)
let topStatement (token : Stream.token) : Error.advice option =
  match token with
  | {kind= TAG; _} ->
      Some
        (Error.advice
           "The attributes of a function are written after its arguments: 'fun name(x : real) @[attribute] { ... }'." )
  | {kind= VAL | MEM; _} | {kind= ID; value= "let" | "var" | "const"; _} ->
      Some (Error.advice "Outside of a function only constants can be declared: 'constant name = value;'.")
  | {kind= ID; value= "function" | "def" | "fn" | "func" | "void"; _} ->
      Some (Error.advice "Functions are declared with 'fun name(x : real) : real { ... }'.")
  | {kind= ID; value= "struct" | "class"; _} ->
      Some (Error.advice "Records are declared with 'type name { val x : real; }'.")
  | {kind= ID; value= "import" | "include" | "use" | "open"; _} ->
      Some (Error.advice "Modules are not imported: use 'Module.name', which is looked up in 'module.vult'.")
  | _ ->
      None
