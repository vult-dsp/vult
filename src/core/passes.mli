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

open Prog

(* Lowers and optimizes a typed program into the form the code generators
   print. Every individual pass is an implementation detail. [observe] is called with the name and
   the result of every stage. *)
val run : ?observe:(string -> prog -> unit) -> Util.Args.args -> prog -> prog

(* The names of the passes that can be skipped with [Util.Args.skip_passes]. They only make the code better:
   the results of the program are the same without them. *)
val optional : string list

(* Rewrites every fix16 type, literal and cast to its real equivalent, for backends that have
   no fixed-point representation. Run before generating table code, so the lookups are
   generated in the target precision. *)
val fix16ToReal : prog -> prog
