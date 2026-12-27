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
let unexpectedToken ~(expected : token_enum) (s : Stream.t) : string option =
  match (Stream.current s, Stream.peekNext s) with
  | {kind= OP; value= "!"; _}, Some {kind= EQUAL; _} ->
      Some "Use '<>' to check that two values are different."
  | {kind= EQUAL; _}, _ when expected = RPAREN ->
      Some "Use '==' to compare two values."
  | {kind= ID; value= name; _}, _ when expected = RPAREN ->
      typeNamed (Stream.previous s).value
      |> Option.map (fun t -> Printf.sprintf "The type is written after the name: '%s : %s'." name t)
  | _ ->
      None

(** Hint for a token that cannot start an expression *)
let expressionStart (token : Stream.token) : string option =
  match token with {kind= OP; value= "!"; _} -> Some "Use 'not(x)' to negate a condition." | _ -> None

(* Hints for the operators that modify a variable. [failed] is right after the variable. *)
let updateOperator ~(start : Stream.t) (failed : Stream.t) : string option =
  (* The variable is only named when it is the whole left side, not in 'a.x += 1' *)
  let name =
    if Stream.location (Stream.skip start) == Stream.location failed then (Stream.current start).value else "x"
  in
  match (Stream.current failed, Stream.peekNext failed) with
  | {kind= OP; value= op; _}, Some {kind= EQUAL; _} when op <> "!" ->
      Some (Printf.sprintf "There is no '%s=' operator. Write '%s = %s %s value;'." op name name op)
  | {kind= OP; value= ("+" | "-") as op; _}, Some {kind= OP; value= next; _} when String.equal op next ->
      Some (Printf.sprintf "There is no '%s%s' operator. Write '%s = %s %s 1;'." op op name name op)
  | _ ->
      None

(** Hint for an invalid statement. [start] is its first token and [failed] the place where the parser
    stopped. *)
let statement ~(start : Stream.t) ~(failed : Stream.t) : string option =
  match (Stream.current start, Stream.peekNext start) with
  | {kind= ID; value= "let" | "var" | "const" | "auto"; _}, Some {kind= ID; value= name; _} ->
      Some (Printf.sprintf "Variables are declared with 'val %s = value;'." name)
  | {kind= ID; value= type_name; _}, Some {kind= ID; value= name; _} ->
      typeNamed type_name
      |> Option.map (fun t -> Printf.sprintf "Variables are declared with 'val %s : %s = value;'." name t)
  | {kind= ID; value= "for"; _}, Some {kind= LPAREN; _} ->
      Some "Loops are written 'iter (i, count) { ... }' or 'while (condition) { ... }'."
  | {kind= ID; value= "switch"; _}, Some {kind= LPAREN; _} ->
      Some "Use 'match (x) { 1 -> { ... } _ -> { ... } }'."
  | {kind= ARROW; _}, _ ->
      Some "The return type is written after a colon: 'fun name(x : real) : real { ... }'."
  | _ ->
      updateOperator ~start failed

(** Hint for a token that cannot start a declaration *)
let topStatement (token : Stream.token) : string option =
  match token with
  | {kind= TAG; _} ->
      Some "The attributes of a function are written after its arguments: 'fun name(x : real) @[attribute] { ... }'."
  | {kind= VAL | MEM; _} | {kind= ID; value= "let" | "var" | "const"; _} ->
      Some "Outside of a function only constants can be declared: 'constant name = value;'."
  | {kind= ID; value= "function" | "def" | "fn" | "func" | "void"; _} ->
      Some "Functions are declared with 'fun name(x : real) : real { ... }'."
  | {kind= ID; value= "struct" | "class"; _} ->
      Some "Records are declared with 'type name { val x : real; }'."
  | {kind= ID; value= "import" | "include" | "use" | "open"; _} ->
      Some "Modules are not imported: use 'Module.name', which is looked up in 'module.vult'."
  | _ ->
      None

(** Adds a hint to a message *)
let addTo (message : string) (hint : string option) : string =
  match hint with None -> message | Some hint -> String.trim message ^ ". " ^ hint
