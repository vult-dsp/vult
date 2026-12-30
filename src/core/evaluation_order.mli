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

(* Keeps the order of evaluation of the expressions that the passes move out of their statement.

   The if-expressions, arrays, records and calls that return tuples are computed in a temporary variable before
   the statement that uses them. That is wrong when something that is evaluated earlier has effects, when the
   right side of '&&' or '||' should not be evaluated, and in the condition of a loop. This runs before the
   passes and rewrites only the statements with these problems. *)

open Prog

val isSimpleValue : exp -> bool
(** Whether the expression can be repeated or stay inside of a conditional expression *)

val isSimpleIf : exp -> bool
(** Whether the if-expression stays as an expression in the generated code *)

val foldMapChildren : ('a -> Prog.exp -> 'a * Prog.exp) -> 'a -> Prog.exp -> 'a * Prog.exp
(** Visits the children of an expression in the order in which they are evaluated *)

val run : prog -> prog
