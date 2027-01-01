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

(* The functions tagged @[table] with their parameters, and the evaluation of the original function, which the checks of
   the tables compare with what the generated code returns *)

open Prog
module Tags = Pparser.Ptags
module Map = Util.Maps.Map

type clipping = Automatic | Requested | Disabled

type table =
  { name: string
  ; loc: Util.Loc.t
  ; min: float
  ; max: float
  ; cells: int
  ; order: int
  ; clipping: clipping
  ; continues: bool  (** with the slope of the last cell, instead of being clipped *)
  ; max_error: float option  (** relative to the range of the results *)
  ; eval: float -> float option
  ; is_slow: bool Lazy.t }

(* The functions that need more iterations and calls than these are slow *)
let max_fast_steps = 50

(* The functions can take very long, or not end, for the inputs that they do not expect *)
let max_steps = 10_000

(* The value of the original function. The points where it is not defined cannot be compared. *)
let evalFunction (iprog : Interpreter.iprog) ~(steps : int) (name : string) : float -> float option =
 fun x ->
  match Map.find_opt name iprog.ifunction_names with
  | None ->
      None
  | Some index -> (
    match Interpreter.callFunctionWithLimit iprog ~steps index [DReal x] with
    | DReal y when Float.is_finite y ->
        Some y
    | _ ->
        None
    | exception (Interpreter.Runtime_error _ | Division_by_zero) ->
        None )

(* [count] + 1 points between two inputs, including them *)
let points (count : int) (first : float) (last : float) : float list =
  CCList.init (count + 1) (fun i -> first +. ((last -. first) *. float_of_int i /. float_of_int count))

(* Without 'order', the tables of fixed-point numbers use lines and the other ones parabolas *)
let orderOf (order : Tags.value option) (input : type_d_) (output : type_d_) : int =
  match (order, input, output) with Some (Int order), _, _ -> order | _, TFix16, TFix16 -> 1 | _ -> 2

(* The fixed-point tables of lines have one more cell when the size is a power of two *)
let fixedCells (size : int) : int =
  let l = Float.log2 (float_of_int size) in
  if l = floor l then size + 1 else size

let cellsOf (order : int) (input : type_d_) (output : type_d_) (size : int) : int =
  match (order, input, output) with 1, TFix16, TFix16 -> fixedCells size | _ -> size

let tableOf (iprog : Interpreter.iprog) (def : function_def) : table option =
  let params =
    Tags.
      [ ("min", TypeReal)
      ; ("max", TypeReal)
      ; ("size", TypeInt)
      ; ("order", TypeInt)
      ; ("bound_check", TypeBool)
      ; ("max_error", TypeReal) ]
  in
  match def with
  | {args= [{t= {t= (TReal | TFix16) as input; _}; _}]; t= _, {t= output; _}; _} -> (
    match Tags.getParameterList def.tags "table" params with
    | [Some (Real min); Some (Real max); Some (Int size); order; bound_check; max_error] when size > 0 && min < max ->
        let clipping =
          match bound_check with Some (Bool false) -> Disabled | Some (Bool true) -> Requested | _ -> Automatic
        in
        let continues = match (order, input, output) with Some (Int 1), TReal, TReal -> true | _ -> false in
        let max_error = match max_error with Some (Real value) -> Some value | _ -> None in
        let name = Option.value ~default:def.name def.info.original_name in
        let order = orderOf order input output in
        let cells = cellsOf order input output size in
        let eval = evalFunction iprog ~steps:max_steps def.name in
        let middle = (min +. max) /. 2.0 in
        let is_slow = lazy (Option.is_none (evalFunction iprog ~steps:max_fast_steps def.name middle)) in
        Some {name; loc= def.loc; min; max; cells; order; clipping; continues; max_error; eval; is_slow}
    | _ ->
        None )
  (* The tables of integers have one value for each input *)
  | _ ->
      None

let findTables (iprog : Interpreter.iprog) (prog : prog) : table Map.t =
  let add tables (top : top_stmt) =
    match top.top with
    | TopFunction (def, _) when Tags.has def.tags "table" ->
        Map.update def.name (fun _ -> tableOf iprog def) tables
    | TopFunction _ | TopExternal _ | TopType _ | TopAlias _ | TopConstant _ ->
        tables
  in
  CCList.fold_left add Map.empty prog
