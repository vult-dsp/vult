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

(* What the functions of a program do besides returning a value. The passes ask it here, so they agree on
   which calls can be removed, repeated or reordered. *)

open Prog

val copy_name : string
(** The function that duplicates a value, inserted by [Copies] *)

(** {1 Purity} *)

(** The functions of the program that only depend on their arguments and change nothing *)
type pure_functions

val unknown_program : pure_functions
(** What is known without looking at the program: only the builtin functions can be pure *)

val pureFunctions : prog -> pure_functions

val joinPure : pure_functions -> pure_functions -> pure_functions
(** The pure functions of two parts of a program *)

val isPureCall : pure_functions -> string -> bool
(** Whether the function with the given name is pure *)

val isPure : pure_functions -> exp -> bool
(** Whether evaluating the expression has no effects, and gives the same value each time *)

val callsOnlyPure : pure_functions -> stmt -> bool
(** Whether all the functions that the statement calls are pure *)

(** {1 Changed arguments} *)

val isAggregate : type_ -> bool
(** Whether the values of the type have parts that can be changed *)

(** The storage where a value is. All the elements of an array are taken as the same place. *)
module Place : sig
  type step = Member of string | Element | Item of int

  type t = {root: string; steps: step list}

  val of_exp : exp -> t option

  val overlaps : t -> t -> bool
end

(** The arguments that each function of the program changes. The external functions declare theirs with
    the tag [mutable]. *)
type signatures

val signatures : prog -> signatures

val changesArgument : signatures -> string -> int -> bool list
(** Whether each of the arguments of a call, which has the given number of them, is changed *)

val foldExpressions : ('a -> exp -> 'a) -> 'a -> stmt -> 'a
(** Applies the function to the expressions of a statement and of the ones nested in it *)

val changedPlaces : signatures -> stmt -> Place.t list
(** The places that the statement assigns or gives to a function that changes them *)

val changedNames : signatures -> stmt -> Util.Maps.Set.t
(** The variables that the statement changes *)
