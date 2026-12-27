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
  let distanceTo candidate = (CCString.edit_distance name candidate, candidate) in
  if String.length name < min_length then None
  else
    candidates
    |> CCList.filter (fun candidate -> String.length candidate >= min_length && not (String.equal name candidate))
    |> CCList.map distanceTo
    |> CCList.filter (fun (distance, _) -> distance <= limit)
    |> CCList.sort compare |> CCList.head_opt |> Option.map snd

let didYouMean (name : string) : string = "Did you mean '" ^ name ^ "'?"
