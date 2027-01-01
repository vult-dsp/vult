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

(* Compares the tables with their functions inside of their range. A table has a line or a parabola in each cell, which
   is the same as the function only at the points where it was evaluated, so the difference is measured between them.
   When it is too large, the same measure is made with more cells to find a size that is enough. *)

open Table_function

(* The largest difference that is accepted, relative to the range of the results of the function *)
let default_max_error = 0.01

(* The largest size that is proposed *)
let max_cells = 4096

(* The cells that are measured in each table *)
let maxMeasured (table : table) : int = if Lazy.force table.is_slow then 64 else max_cells

(* The point of a table with the largest difference *)
type difference = {input: float; expected: float; returned: float}

let sizeOf ({expected; returned; _} : difference) : float = Float.abs (expected -. returned)

(* The points of a cell where the polynomial of an order is made, and the ones where it is further from the function,
   from 0 to 1 *)
let pointsOf (order : int) : float list * float list =
  if order = 1 then ([0.0; 1.0], [0.5]) else ([0.0; 0.5; 1.0], [0.21; 0.79])

let polynomialOf (points : (float * float) list) : (float -> float) option =
  match points with
  | [a; b] ->
      let c0, c1 = Util.Fitting.lagrange2 a b in
      Some (fun u -> c0 +. (c1 *. u))
  | [a; b; c] ->
      let c0, c1, c2 = Util.Fitting.lagrange3 a b c in
      Some (fun u -> c0 +. (u *. (c1 +. (c2 *. u))))
  | _ ->
      None

(* The differences in one cell. There are none where the function is not defined. *)
let measureCell (table : table) ~(cells : int) (cell : int) : difference list =
  let width = (table.max -. table.min) /. float_of_int cells in
  let inputOf u = table.min +. ((float_of_int cell +. u) *. width) in
  let evaluate u = Option.map (fun y -> (u, y)) (table.eval (inputOf u)) in
  let nodes, between = pointsOf table.order in
  let compareWith polynomial u =
    Option.map (fun (u, expected) -> {input= inputOf u; expected; returned= polynomial u}) (evaluate u)
  in
  let defined = CCList.filter_map evaluate nodes in
  let isComplete = CCList.compare_lengths defined nodes = 0 in
  match polynomialOf defined with
  | Some polynomial when isComplete ->
      CCList.filter_map (compareWith polynomial) between
  | Some _ | None ->
      []

(* The cells to measure: all of them, or some at the same distance with the first and the last ones *)
let chooseCells (table : table) ~(cells : int) : int list =
  let max_measured = maxMeasured table in
  if cells <= max_measured then CCList.init cells Fun.id
  else CCList.init max_measured (fun i -> i * (cells - 1) / (max_measured - 1))

(* The cell that has an input *)
let cellOf (table : table) ~(cells : int) (input : float) : int =
  let cell = (input -. table.min) /. (table.max -. table.min) *. float_of_int cells in
  max 0 (min (cells - 1) (int_of_float cell))

(* The first one of the largest differences. The ones that are only larger because of the rounding are ignored, since it
   depends on the processor. *)
let largest (first : difference) (rest : difference list) : difference =
  let isLarger a b = sizeOf a > sizeOf b *. (1.0 +. 1e-9) in
  CCList.fold_left (fun a b -> if isLarger b a then b else a) first rest

(* The differences with a number of cells. Besides the chosen cells, it measures the ones of other inputs. *)
let measure (table : table) ~(cells : int) (inputs : float list) : difference list =
  CCList.map (cellOf table ~cells) inputs @ chooseCells table ~cells |> CCList.flat_map (measureCell table ~cells)

(* The difference between the smallest and the largest results *)
let rangeOf (table : table) (differences : difference list) : float =
  let results =
    CCList.filter_map table.eval [table.min; table.max] @ CCList.map (fun {expected; _} -> expected) differences
  in
  CCList.fold_left Float.max neg_infinity results -. CCList.fold_left Float.min infinity results

(* The smallest power of two that is enough. The inputs are the worst ones of the smaller sizes. *)
let rec findSize (table : table) ~(limit : float) ~(cells : int) (inputs : float list) : int option =
  if cells > max_cells then None
  else
    match measure table ~cells inputs with
    | [] ->
        None
    | first :: rest ->
        let worst = largest first rest in
        if sizeOf worst <= limit then Some cells else findSize table ~limit ~cells:(2 * cells) (worst.input :: inputs)

let rec nextPowerOfTwo ?(power = 1) (n : int) : int = if power > n then power else nextPowerOfTwo ~power:(2 * power) n

let hintOf (size : int option) : string =
  match size with
  | Some size ->
      Printf.sprintf "Use 'size = %i', or accept the difference with 'max_error'." size
  | None ->
      "The function changes too fast there for a table. Change its range, or accept the difference with 'max_error'."

let warningOf (table : table) ~(range : float) ~(limit : float) (worst : difference) : Util.Error.warning =
  let size = findSize table ~limit ~cells:(nextPowerOfTwo table.cells) [worst.input] in
  let percentage = 100.0 *. sizeOf worst /. range in
  let msg =
    Printf.sprintf
      "The table '%s' is not accurate: for %g it returns %g instead of %g, a difference of %.3g%% of the range of its \
       results."
      table.name worst.input worst.returned worst.expected percentage
  in
  Util.Error.makeWarning ~advice:{hint= hintOf size; fix= None} TableAccuracy msg table.loc

let checkTable (table : table) : Util.Error.warning option =
  match measure table ~cells:table.cells [] with
  | [] ->
      None
  | first :: rest as differences ->
      let worst = largest first rest in
      let range = rangeOf table differences in
      let limit = Option.value ~default:default_max_error table.max_error *. range in
      (* The differences of the functions that are almost constant come from the rounding *)
      let isConstant = range <= 1e-9 *. Float.abs worst.expected in
      if sizeOf worst > limit && not isConstant then Some (warningOf table ~range ~limit worst) else None

let check (iprog : Interpreter.iprog) (prog : Prog.prog) : Util.Error.warning list =
  Map.values (findTables iprog prog) |> CCList.of_iter |> CCList.filter_map checkTable |> Util.Error.sortWarnings
