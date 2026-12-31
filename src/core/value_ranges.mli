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

(* Finds the values that the variables of the whole program can have, to know which checks are not necessary *)

type value = {low: float; high: float; nan: bool}

(** A call to a function replaced by a table, and the numbers that it receives *)
type input = {table: Prog.function_def; call: Util.Loc.t; value: value}

val tableInputs : Prog.prog -> input list
(** The inputs of the tables. A bound is infinite when it is not known. *)

val report : Prog.prog -> string
(** Lists the calls to 'clip', 'min' and 'max' that never change their value, and the indices and divisors that are
    always valid. It assumes that the state is only changed by the functions of the program. *)

val limit : Prog.prog -> Prog.prog
(** Adds to every number a 'clip' to the values found for it, to test the analysis: the results cannot change *)
