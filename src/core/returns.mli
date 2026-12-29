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

(* Finds the functions that can end without returning a value *)

(** The declarations, with the enumerations that the type checker chose for the values that belong to several *)
type context

val beforeTyping : Env.env -> context

val afterTyping : Env.env -> Typed.stmt list -> context
(** The context for a function with the given body *)

val contains : Pparser.Syntax.stmt -> bool
(** Whether the statement has any return *)

val check : context -> Typed.type_ -> Pparser.Syntax.stmt -> Util.Loc.t -> unit
(** Reports a function that returns a value of the given type, but not in all its paths *)

val isTrue : Pparser.Syntax.exp -> bool
(** Whether the condition is the literal 'true' *)

val isGuaranteed : context -> Pparser.Syntax.stmt -> bool
(** Whether every path of the statement ends in a return. A loop can run zero times, unless its condition is
    'true'. *)

val isExhaustive : context -> Pparser.Syntax.pattern list -> bool
(** Whether every value is accepted by some of the patterns *)

val isExhaustiveForAnyType : context -> Pparser.Syntax.pattern list -> bool
(** Like [isExhaustive], for every enumeration that the values can belong to. The type of the values can be
    decided without the last pattern: the enumerations with a single value are not accepted. *)

val withoutGroups : Pparser.Syntax.pattern -> Pparser.Syntax.pattern_d

val enumValue : Pparser.Syntax.pattern -> Pparser.Syntax.path option
(** The value of an enumeration that the pattern matches *)

val enumerationsWith : context -> Pparser.Syntax.path -> string list list
(** The names of the values of each enumeration that the value can belong to *)
