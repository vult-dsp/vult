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

(* Finds the name that was probably meant when a name does not exist *)

(* Names shorter than this are close to too many others *)
let min_length = 3

let max_distance (name : string) : int = if String.length name <= 4 then 1 else 2

(** The candidate that is closest to the name, if there is any similar enough *)
let nearest (name : string) (candidates : string list) : string option =
  let limit = max_distance name in
  let length = String.length name in
  (* Comparing the lengths avoids computing most of the distances *)
  let isPossible candidate =
    let candidate_length = String.length candidate in
    candidate_length >= min_length && abs (candidate_length - length) <= limit && not (String.equal name candidate)
  in
  let closest best candidate =
    if not (isPossible candidate) then best
    else
      let found = (CCString.edit_distance name candidate, candidate) in
      match best with Some best when compare best found <= 0 -> Some best | Some _ | None -> Some found
  in
  if length < min_length then None
  else
    match CCList.fold_left closest None candidates with
    | Some (distance, candidate) when distance <= limit ->
        Some candidate
    | Some _ | None ->
        None

(** Advice to write [name] in place of the code at [loc], which is written [replacement] there *)
let didYouMean ?(replacement : string option) (loc : Util.Loc.t) (name : string) : Util.Error.advice =
  let replacement = Option.value ~default:name replacement in
  Util.Error.advice ~fix:(Util.Error.replaceWith loc replacement) ("Did you mean '" ^ name ^ "'?")
