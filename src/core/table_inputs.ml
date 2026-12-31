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

(* A clipped table returns the value at the end of its range for the inputs that are beyond it, and the tables of reals
   with 'order = 1' continue with the slope of the last cell, unless they have 'bound_check = true'. That is right for
   the functions that do the same, like 'tanh' when it is clipped, so the original function is evaluated there to know
   whether it has another value. *)

open Prog
module Tags = Pparser.Ptags
module Map = Util.Maps.Map

type clipping = Automatic | Requested | Disabled

(* What the table returns beyond one end: 'value + slope * (x - edge)' *)
type line = {edge: float; value: float; slope: float}

(* The values of the original function that are needed to compare it *)
type results = {size: float  (** between the smallest and the largest one *); below: line; above: line}

type table =
  { name: string
  ; min: float
  ; max: float
  ; clipping: clipping
  ; continues: bool  (** with the slope of the last cell, instead of being clipped *)
  ; eval: float -> float option
  ; results: results option Lazy.t }

(* The furthest input beyond each end of the table *)
type excess = Below of float | Above of float

(* An input with a different value in the original function and in the table *)
type difference = {input: float; expected: float; returned: float}

(* The largest difference that is accepted, relative to the range of the results of the table *)
let tolerance = 0.01

(* The bounds of the inputs are not exact. A table that is not clipped cannot be read beyond its end, so the margin only
   covers the rounding to 32 bits. *)
let marginOf (table : table) : float =
  let width = table.max -. table.min in
  match table.clipping with
  | Automatic | Requested ->
      0.01 *. width
  | Disabled ->
      1e-5 *. Float.max width (Float.max (Float.abs table.min) (Float.abs table.max))

(* The functions can take very long, or not end, for the inputs that they do not expect *)
let max_steps = 10_000

(* The value of the original function. The points where it is not defined cannot be compared. *)
let evalFunction (iprog : Interpreter.iprog) (name : string) : float -> float option =
 fun x ->
  match Map.find_opt name iprog.ifunction_names with
  | None ->
      None
  | Some index -> (
    match Interpreter.callFunctionWithLimit iprog ~steps:max_steps index [DReal x] with
    | DReal y when Float.is_finite y ->
        Some y
    | _ ->
        None
    | exception (Interpreter.Runtime_error _ | Division_by_zero) ->
        None )

(* [count] + 1 points between two inputs, including them *)
let points (count : int) (first : float) (last : float) : float list =
  CCList.init (count + 1) (fun i -> first +. ((last -. first) *. float_of_int i /. float_of_int count))

let findResults ~(eval : float -> float option) ~(continues : bool) ~(min : float) ~(max : float) (cells : int) :
    results option =
  let cell = (max -. min) /. float_of_int cells in
  let lineFrom edge inner =
    match (eval edge, eval inner) with
    | Some value, Some previous ->
        Some {edge; value; slope= (if continues then (value -. previous) /. (edge -. inner) else 0.0)}
    | _ ->
        None
  in
  match (CCList.filter_map eval (points 64 min max), lineFrom min (min +. cell), lineFrom max (max -. cell)) with
  | first :: rest, Some below, Some above ->
      let size = CCList.fold_left Float.max first rest -. CCList.fold_left Float.min first rest in
      Some {size; below; above}
  | _ ->
      None

let tableOf (iprog : Interpreter.iprog) (def : function_def) : table option =
  let params =
    Tags.[("min", TypeReal); ("max", TypeReal); ("size", TypeInt); ("order", TypeInt); ("bound_check", TypeBool)]
  in
  match def with
  | {args= [{t= {t= (TReal | TFix16) as input; _}; _}]; t= _, {t= output; _}; _} -> (
    match Tags.getParameterList def.tags "table" params with
    | [Some (Real min); Some (Real max); Some (Int size); order; bound_check] when size > 0 && min < max ->
        let clipping =
          match bound_check with Some (Bool false) -> Disabled | Some (Bool true) -> Requested | _ -> Automatic
        in
        let continues = match (order, input, output) with Some (Int 1), TReal, TReal -> true | _ -> false in
        let eval = evalFunction iprog def.name in
        let results = lazy (findResults ~eval ~continues ~min ~max size) in
        let name = Option.value ~default:def.name def.info.original_name in
        Some {name; min; max; clipping; continues; eval; results}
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

let findExcesses (table : table) (value : Value_ranges.value) : excess list =
  let margin = marginOf table in
  let isKnown n = Float.abs n < 1e30 in
  let below = if value.low < table.min -. margin && isKnown value.low then [Below value.low] else [] in
  let above = if value.high > table.max +. margin && isKnown value.high then [Above value.high] else [] in
  below @ above

let sizeOf ({expected; returned; _} : difference) : float = Float.abs (expected -. returned)

(* What the table returns for an input beyond the end of the line *)
let valueOn ({edge; value; slope} : line) (input : float) : float = value +. (slope *. (input -. edge))

let findDifferences (table : table) (results : results) (excess : excess) : difference list =
  let line, furthest =
    match excess with Below input -> (results.below, input) | Above input -> (results.above, input)
  in
  let compare input = Option.map (fun expected -> {input; expected; returned= valueOn line input}) (table.eval input) in
  CCList.filter_map compare (points 16 line.edge furthest)

(* The largest difference, when it is not accepted *)
let findWorst (table : table) (excesses : excess list) : difference option =
  Option.bind (Lazy.force table.results) (fun results ->
      match CCList.flat_map (findDifferences table results) excesses with
      | [] ->
          None
      | first :: rest ->
          let worst = CCList.fold_left (fun a b -> if sizeOf b > sizeOf a then b else a) first rest in
          if sizeOf worst > tolerance *. results.size then Some worst else None )

let describe (table : table) (excesses : excess list) : string =
  let print = function Below input | Above input -> Printf.sprintf "%g" input in
  Printf.sprintf "The input of the table '%s' can be %s, but its range is %g to %g" table.name
    (String.concat " or " (CCList.map print excesses))
    table.min table.max

let hintOf (table : table) : string =
  match table.clipping with
  | Disabled ->
      "Clip the input, or remove 'bound_check = false'."
  | Automatic when table.continues ->
      "A table with 'order = 1' continues with the slope of the last cell. Add 'bound_check = true' to hold the value \
       at the end, clip the input, or change the range of the table."
  | Automatic | Requested ->
      "Change the range of the table, or add 'bound_check = true' to it if this is intended."

let makeWarning ?(notes : Util.Error.note list option) (table : table) (msg : string) (call : Util.Loc.t) :
    Util.Error.warning =
  Util.Error.makeWarning ~advice:{hint= hintOf table; fix= None} ?notes TableInput msg call

let warningOf (table : table) (call : Util.Loc.t) (excesses : excess list) : Util.Error.warning option =
  match (excesses, table.clipping) with
  | [], _ | _, Requested ->
      None
  | _, Disabled ->
      Some (makeWarning table (describe table excesses ^ " and it has 'bound_check = false'.") call)
  | _, Automatic ->
      Option.map
        (fun {input; expected; returned} ->
          let description = describe table excesses in
          let msg = Printf.sprintf "%s: for %g it returns %g instead of %g." description input returned expected in
          makeWarning table msg call )
        (findWorst table excesses)

(* ---- Evaluations *)

let compareInput (table : table) ~(input : float) ~(result : float) : Interpreter.finding option =
  let finding size reason : Interpreter.finding =
    let describe call notes =
      let input = Printf.sprintf "The input of the table '%s' is %g here" table.name input in
      makeWarning ~notes table (Printf.sprintf "%s, but its range is %g to %g%s." input table.min table.max reason) call
    in
    {size; describe}
  in
  match table.clipping with
  | Requested ->
      None
  | Disabled ->
      let distance = Float.max (table.min -. input) (input -. table.max) in
      Some (finding distance " and it has 'bound_check = false'")
  | Automatic ->
      Option.bind (Lazy.force table.results) (fun results ->
          let returned = valueOn (if input < table.min then results.below else results.above) input in
          let size = Float.abs (result -. returned) in
          if size > tolerance *. results.size then
            Some (finding size (Printf.sprintf ": the generated code returns %g instead of %g" returned result))
          else None )

let monitor (iprog : Interpreter.iprog) (def : function_def) : Interpreter.monitor option =
  let monitorOf (table : table) : Interpreter.monitor =
    let margin = marginOf table in
    {low= table.min -. margin; high= table.max +. margin; compare= compareInput table}
  in
  if Tags.has def.tags "table" then Option.map monitorOf (tableOf iprog def) else None

let comparePositions (a : Util.Error.warning) (b : Util.Error.warning) : int =
  let position (w : Util.Error.warning) = (Util.Loc.file w.loc, w.loc.start_pos.pos_cnum) in
  CCPair.compare String.compare Int.compare (position a) (position b)

let check (iprog : Interpreter.iprog) (prog : prog) : Util.Error.warning list =
  let tables = findTables iprog prog in
  let checkInput ({table= {name; _}; call; value} : Value_ranges.input) =
    Option.bind (Map.find_opt name tables) (fun table -> warningOf table call (findExcesses table value))
  in
  if Map.is_empty tables then []
  else CCList.filter_map checkInput (Value_ranges.tableInputs prog) |> CCList.sort comparePositions
