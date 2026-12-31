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

(* The program is executed with an interval for every value.
   - The local variables and the members of a record that a function uses directly are followed statement by statement.
   - Everything that is shared by the functions is a cell, which has all the values ever stored: the arguments, the
     results, the arrays, and each member of a record type, which is the same cell for all the records of the type.

   [step] executes every function once: it reads the cells found before and returns the values that are stored. It is
   repeated until the cells contain everything that is stored. The bounds that keep growing jump to the next constant
   of the program, which is where most of the checks stop them, and in the end to infinity.

   The bounds of the reals are extended when they do not fit in 32 bits, since the generated code rounds them. The
   literals are rounded too, but only in some languages, so the program is analyzed once for each [precision].

   The operations are taken in the order of the program: a compiler that reorders the ones of the reals, for example
   with -ffast-math, can go beyond a bound by a rounding error. *)

open Prog
module Map = Util.Maps.Map
module Set = Util.Maps.Set

(* {1 Intervals} *)

(* The booleans are 0 and 1. The bounds do not tell anything about a value that is not a number. *)
type value = {low: float; high: float; nan: bool}

(* Whether an operation between reals can give something that is not a number *)
type certainty = Strict | WithoutNan

(* The generated code has reals of 32 bits in C++, Java and Zig, and of 64 bits in the other languages *)
type precision = Single | Double

let point (n : float) : value = {low= n; high= n; nan= false}

let boolean : value = {low= 0.0; high= 1.0; nan= false}

let min_int32 = -2147483648.0

let max_int32 = 2147483647.0

let any_int : value = {low= min_int32; high= max_int32; nan= false}

let any_real : value = {low= neg_infinity; high= infinity; nan= true}

(* The largest fixed-point number *)
let max_fix16 = 32768.0 -. (1.0 /. 65536.0)

(* What to do with the bounds that are not known. The next constant of the program is a good guess for the ones that
   grow, since it is verified, but it does not tell that the value can be reached. With [ToInfinity] every bound that is
   not known is infinite, also when the numbers wrap around. *)
type growth = ToConstants | ToInfinity

let limitsOf (t : type_) : value =
  match t.t with
  | TInt ->
      any_int
  | TInt16 ->
      {low= -32768.0; high= 32767.0; nan= false}
  | TBool ->
      boolean
  | TFix16 ->
      {low= -32768.0; high= max_fix16; nan= false}
  | TReal | TVoid _ | TString | TArray _ | TList _ | TStruct _ | TTuple _ | TEmptyType ->
      any_real

let anyOf (growth : growth) (t : type_) : value =
  match (growth, t.t) with
  | ToInfinity, (TInt | TInt16 | TFix16) ->
      {any_real with nan= false}
  | (ToConstants | ToInfinity), _ ->
      limitsOf t

let isWithin (a : value) (b : value) : bool = a.low >= b.low && a.high <= b.high

let contains (a : value) (n : float) : bool = a.low <= n && n <= a.high

let isUnbounded (a : value) : bool = a.low = neg_infinity || a.high = infinity

let join (a : value) (b : value) : value =
  {low= Float.min a.low b.low; high= Float.max a.high b.high; nan= a.nan || b.nan}

let equal (a : value) (b : value) : bool = a.low = b.low && a.high = b.high && Bool.equal a.nan b.nan

let max_float32 = 3.4e38

(* The basic operations are rounded to the closest value, so they do not go beyond a bound that has 32 bits *)
let isExact (n : float) : bool = Int32.float_of_bits (Int32.bits_of_float n) = n

let roundDown (n : float) : float =
  let n = n -. (Float.abs n *. 2.4e-7) -. 1e-44 in
  if Float.is_nan n || n < -.max_float32 then neg_infinity else n

let roundUp (n : float) : float =
  let n = n +. (Float.abs n *. 2.4e-7) +. 1e-44 in
  if Float.is_nan n || n > max_float32 then infinity else n

(* The value of an operation with integers or fixed-point numbers, which wrap around *)
let wrapped (growth : growth) (t : type_) (value : value) : value =
  let limits = limitsOf t in
  match growth with
  | _ when isWithin value limits ->
      value
  | ToConstants ->
      limits
  | ToInfinity ->
      { value with
        low= (if value.low < limits.low then neg_infinity else value.low)
      ; high= (if value.high > limits.high then infinity else value.high) }

(* The result of an operation of the given type *)
let result (growth : growth) (t : type_) ~(nan : bool) (low : float) (high : float) : value =
  match t.t with
  | TReal ->
      {low= (if isExact low then low else roundDown low); high= (if isExact high then high else roundUp high); nan}
  | TFix16 ->
      wrapped growth t {low= low -. 0.0001; high= high +. 0.0001; nan= false}
  | TInt | TInt16 | TBool | TVoid _ | TString | TArray _ | TList _ | TStruct _ | TTuple _ | TEmptyType ->
      wrapped growth t {low; high; nan= false}

let corners (growth : growth) (t : type_) ~(nan : bool) (op : float -> float -> float) (a : value) (b : value) : value =
  let values = [op a.low b.low; op a.low b.high; op a.high b.low; op a.high b.high] in
  result growth t ~nan (CCList.fold_left Float.min infinity values) (CCList.fold_left Float.max neg_infinity values)

let negate (a : value) : value = {a with low= -.a.high; high= -.a.low}

let add (growth : growth) (t : type_) (a : value) (b : value) : value =
  let opposite = (a.low = neg_infinity && b.high = infinity) || (a.high = infinity && b.low = neg_infinity) in
  result growth t ~nan:(a.nan || b.nan || opposite) (a.low +. b.low) (a.high +. b.high)

let multiply (growth : growth) (t : type_) (a : value) (b : value) : value =
  let product x y = if x = 0.0 || y = 0.0 then 0.0 else x *. y in
  let nan = a.nan || b.nan || (isUnbounded a && contains b 0.0) || (isUnbounded b && contains a 0.0) in
  corners growth t ~nan product a b

let isInteger (t : type_) : bool =
  match t.t with
  | TInt | TInt16 ->
      true
  | TReal | TFix16 | TBool | TVoid _ | TString | TArray _ | TList _ | TStruct _ | TTuple _ | TEmptyType ->
      false

let divide (growth : growth) (t : type_) (a : value) (b : value) : value =
  let quotient x y =
    let q = if Float.abs x = infinity && Float.abs y = infinity then 0.0 else x /. y in
    if isInteger t then Float.trunc q else q
  in
  let nan = a.nan || b.nan || (isUnbounded a && isUnbounded b) in
  (* The quotient of two infinite bounds can have any size. A zero can be negative, so it gives both infinities. *)
  if contains b 0.0 || (isUnbounded a && isUnbounded b) then anyOf growth t else corners growth t ~nan quotient a b

(* The result has the sign of the dividend *)
let modulo (growth : growth) (t : type_) (a : value) (b : value) : value =
  if b.low <= 0.0 || not (isInteger t) then anyOf growth t
  else if a.low = a.high && b.low = b.high then point (Float.rem a.low b.low)
  else
    let largest = b.high -. 1.0 in
    { low= (if a.low >= 0.0 then 0.0 else Float.max a.low (-.largest))
    ; high= (if a.high <= 0.0 then 0.0 else Float.min a.high largest)
    ; nan= false }

let bitAnd (growth : growth) (t : type_) (a : value) (b : value) : value =
  match (a.low >= 0.0, b.low >= 0.0) with
  | true, true ->
      {low= 0.0; high= Float.min a.high b.high; nan= false}
  | true, false ->
      {low= 0.0; high= a.high; nan= false}
  | false, true ->
      {low= 0.0; high= b.high; nan= false}
  | false, false ->
      anyOf growth t

let operation (growth : growth) (op : operator) (t : type_) (a : value) (b : value) : value =
  match op with
  | OpAdd ->
      add growth t a b
  | OpSub ->
      add growth t a (negate b)
  | OpMul ->
      multiply growth t a b
  | OpDiv ->
      divide growth t a b
  | OpMod ->
      modulo growth t a b
  | OpBand ->
      bitAnd growth t a b
  | OpRsh when b.low >= 0.0 && b.high < 32.0 ->
      corners growth t ~nan:false (fun x y -> Float.floor (x /. Float.pow 2.0 y)) a b
  | OpBor | OpBxor | OpLsh | OpRsh ->
      anyOf growth t
  | OpLand | OpLor | OpEq | OpNe | OpLt | OpLe | OpGt | OpGe ->
      boolean

(* The functions of the libraries can have an error in the last digits. The error of the ones of fixed-point numbers is
   not known. *)
let monotonic (growth : growth) (t : type_) (f : float -> float) (a : value) : value =
  match t.t with TFix16 -> anyOf growth t | _ -> result growth t ~nan:a.nan (roundDown (f a.low)) (roundUp (f a.high))

(* The results between -1 and 1. The approximations of fixed-point numbers go a little beyond. *)
let unitary (t : type_) ~(nan : bool) : value =
  match t.t with TFix16 -> {low= -1.01; high= 1.01; nan= false} | _ -> {low= -1.0; high= 1.0; nan}

(* The comparison with something that is not a number selects any of the two values *)
let select (a : value) (b : value) (selected : value) : value =
  if a.nan || b.nan then {(join a b) with nan= true} else selected

let clip (value : value) (low : value) (high : value) : value =
  if low.nan || high.nan || low.high > high.low then join value (join low high)
  else
    { low= Float.min high.low (Float.max value.low low.low)
    ; high= Float.min high.high (Float.max value.high low.high)
    ; nan= value.nan || low.nan || high.nan }

(* The fixed-point numbers are rounded down in some cases, and the other ones towards zero *)
let toInteger (growth : growth) (t : type_) (from : type_ option) (a : value) : value =
  let low = match from with Some {t= TFix16; _} -> Float.floor a.low | Some _ | None -> Float.trunc a.low in
  if a.nan then anyOf growth t else result growth t ~nan:false low (Float.trunc a.high)

let builtin (growth : growth) (name : string) (from : type_ option) (t : type_) (args : value list) : value =
  match (name, args) with
  | "clip", [value; low; high] ->
      clip value low high
  | "min", [a; b] ->
      select a b {low= Float.min a.low b.low; high= Float.min a.high b.high; nan= false}
  | "max", [a; b] ->
      select a b {low= Float.max a.low b.low; high= Float.max a.high b.high; nan= false}
  | "abs", [a] ->
      let largest = Float.max (Float.abs a.low) (Float.abs a.high) in
      let smallest = if contains a 0.0 then 0.0 else Float.min (Float.abs a.low) (Float.abs a.high) in
      (* The absolute value of the smallest number does not fit: it saturates in fixed-point *)
      let largest = match t.t with TFix16 -> Float.min largest max_fix16 | _ -> largest in
      if largest > (anyOf growth t).high then anyOf growth t else {low= smallest; high= largest; nan= a.nan}
  | "floor", [a] ->
      {a with low= Float.floor a.low; high= Float.floor a.high}
  | "ceil", [a] ->
      let value = {a with low= Float.ceil a.low; high= Float.ceil a.high} in
      if isWithin value (anyOf growth t) then value else anyOf growth t
  | ("sin" | "cos"), [a] ->
      unitary t ~nan:(a.nan || isUnbounded a)
  | "tanh", [a] ->
      unitary t ~nan:a.nan
  | "exp", [a] -> (
      let value = monotonic growth t exp a in
      match t.t with TFix16 -> value | _ -> {value with low= Float.max 0.0 value.low} )
  | "sqrt", [a] when a.low >= 0.0 ->
      let value = monotonic growth t sqrt a in
      {value with low= Float.max 0.0 value.low}
  | ("log" | "log10"), [a] when a.low > 0.0 ->
      monotonic growth t (if String.equal name "log" then log else log10) a
  | ("int" | "int16" | "float_to_int" | "fix_to_int"), [a] ->
      toInteger growth t from a
  | "real", [a] -> (
    match from with Some {t= TInt | TInt16 | TBool; _} -> result growth t ~nan:false a.low a.high | _ -> a )
  | "fix16", [a] when not a.nan ->
      let steps = 65536.0 in
      wrapped growth t
        {low= Float.floor (a.low *. steps) /. steps; high= Float.ceil (a.high *. steps) /. steps; nan= false}
  | "random", [] ->
      boolean
  | "irandom", [] ->
      {any_int with low= 0.0}
  | "samplerate", [] ->
      {low= 0.0; high= infinity; nan= false}
  | "eps", [] ->
      {low= 0.0; high= 1.0; nan= false}
  | _ ->
      anyOf growth t

(* {1 The state of the execution} *)

(* A call to a function replaced by a table *)
type input = {table: function_def; call: Util.Loc.t; value: value}

(* [leaf] is the cell of a member of a record. It receives the value when it can be seen by other functions, if the
   function changed it. *)
type variable = {value: value; leaf: string option; changed: bool}

type variables = variable Map.t

(* What is saved about the expressions, once the cells are known *)
type records = Nothing | Checks | Ranges | Inputs

type kind = Clip | MinMax | Index | Divisor

type site = {kind: kind; fn: string; loc: Util.Loc.t; text: string; valid: bool}

type flow =
  { variables: variables option  (** nothing in the code that cannot be reached *)
  ; stored: value Map.t  (** the values stored in the cells *)
  ; sites: site Map.t
  ; ranges: value Map.t  (** the values of every expression *)
  ; inputs: input Map.t
  ; records: records }

type context =
  { cells: value Map.t  (** what was found before *)
  ; signatures: Effects.signatures
  ; functions: function_def Map.t
  ; simple: stmt Map.t  (** the bodies that are evaluated again in every call *)
  ; inside: Set.t Map.t  (** the record types that are part of each one *)
  ; members: type_ Map.t  (** the type of the cell of each member that is a number or an array of them *)
  ; thresholds: float list
  ; growth: growth
  ; certainty: certainty
  ; precision: precision
  ; repetitions: int  (** of a loop, before its bounds jump to infinity *)
  ; fn: string }

let emptyFlow : flow =
  {variables= None; stored= Map.empty; sites= Map.empty; ranges= Map.empty; inputs= Map.empty; records= Nothing}

let cellOfVariable (fn : string) (name : string) : string = fn ^ "/" ^ name

let cellOfMember (path : string) (name : string) : string = path ^ "." ^ name

let cellOfResult (fn : string) : string = fn ^ "()"

(* The type of the elements that are not arrays *)
let rec elementType (t : type_) : type_ = match t.t with TArray (_, t) | TList t -> elementType t | _ -> t

let isScalar (t : type_) : bool =
  match t.t with
  | TInt | TInt16 | TReal | TFix16 | TBool ->
      true
  | TVoid _ | TString | TArray _ | TList _ | TStruct _ | TTuple _ | TEmptyType ->
      false

let checked (context : context) (value : value) : value =
  match context.certainty with Strict -> value | WithoutNan -> {value with nan= false}

(* The variables start with zeros *)
let readCell (context : context) (cell : string) : value =
  match Map.find_opt cell context.cells with Some value -> value | None -> point 0.0

let store (flow : flow) (cell : string) (value : value) : flow =
  let update = function None -> Some value | Some previous -> Some (join previous value) in
  {flow with stored= Map.update cell update flow.stored}

(* The cell with the elements of an array of numbers, or with the value of a member *)
let rec cellOfExp (context : context) (e : exp) : string option =
  match e.e with
  | EId name ->
      let local = cellOfVariable context.fn name in
      Some (if Map.mem name context.cells then name else local)
  | EMember ({t= {t= TStruct {path; _}; _}; _}, name) ->
      Some (cellOfMember path name)
  | EIndex {e; _} | ECall {path= "wrap_array" | "list_get" | "copy"; args= e :: _} ->
      cellOfExp context e
  | ECall {path; _} when Map.mem path context.functions ->
      Some (cellOfResult path)
  | _ ->
      None

let rec cellOfLexp (context : context) (l : lexp) : string option =
  match l.l with
  | LId name ->
      Some (cellOfVariable context.fn name)
  | LMember ({t= {t= TStruct {path; _}; _}; _}, name) ->
      Some (cellOfMember path name)
  | LIndex {e; _} ->
      cellOfLexp context e
  | LMember _ | LTuple _ | LWild ->
      None

(* The name of a variable or of a member of one that does not depend on an index *)
let rec nameOfExp (e : exp) : string option =
  match e.e with
  | EId name ->
      Some name
  | EMember (e, member) ->
      Option.map (fun name -> name ^ "." ^ member) (nameOfExp e)
  | _ ->
      None

let rec nameOfLexp (l : lexp) : string option =
  match l.l with
  | LId name ->
      Some name
  | LMember (l, member) ->
      Option.map (fun name -> name ^ "." ^ member) (nameOfLexp l)
  | LWild | LIndex _ | LTuple _ ->
      None

(* {2 Members that are followed}

   Two arguments can be the same record, so a value can be read and changed with more than one name *)

let sameLeaf (leaf : string option) (variable : variable) : bool =
  Option.is_some leaf && Option.equal String.equal leaf variable.leaf

(* The value of a member that can also be followed with other names *)
let readMember (context : context) (variables : variables) (cell : string) : value =
  Map.fold
    (fun _ variable value -> if sameLeaf (Some cell) variable then join value variable.value else value)
    variables (readCell context cell)

let readVariable (context : context) (variables : variables) (name : string) (leaf : string option) (t : type_) : value
    =
  match (Map.find_opt name variables, leaf) with
  | Some {value; _}, _ ->
      value
  | None, Some cell ->
      readMember context variables cell
  | None, None ->
      anyOf context.growth t

(* The members that can be the one that receives the value *)
let updateMembers (variables : variables) (leaf : string option) (value : value) : variables =
  Map.map (fun v -> if sameLeaf leaf v then {v with value= join v.value value; changed= true} else v) variables

let setVariable (variables : variables) (name : string) (leaf : string option) (value : value) : variables =
  updateMembers variables leaf value |> Map.add name {value; leaf; changed= Option.is_some leaf}

(* Stores the members that changed, before other functions can read them. [isVisible] tells which ones. *)
let publish (flow : flow) (isVisible : string -> bool) : flow =
  match flow.variables with
  | None ->
      flow
  | Some variables ->
      let seen, hidden =
        Map.partition (fun _ v -> match v.leaf with Some leaf -> isVisible leaf | None -> false) variables
      in
      Map.fold
        (fun _ v flow -> match v.leaf with Some leaf when v.changed -> store flow leaf v.value | _ -> flow)
        seen {flow with variables= Some hidden}

let isMemberInside (context : context) (path : string) (cell : string) : bool =
  Map.get_or ~default:(Set.singleton path) path context.inside
  |> Set.exists (fun path -> CCString.prefix ~pre:(path ^ ".") cell)

(* Before a record is read or changed as a whole *)
let publishRecords (context : context) (flow : flow) (t : type_) : flow =
  match (elementType t).t with TStruct {path; _} -> publish flow (isMemberInside context path) | _ -> flow

(* The members of the records of the type can have any value *)
let storeAnything (context : context) (stored : value Map.t) (t : type_) : value Map.t =
  match (elementType t).t with
  | TStruct {path; _} ->
      Map.fold
        (fun cell t stored ->
          if isMemberInside context path cell then Map.add cell (checked context (anyOf context.growth t)) stored
          else stored )
        context.members stored
  | _ ->
      stored

(* {2 Variables that hide others} *)

let isPartOf (name : string) (variable : string) : bool =
  String.equal name variable || CCString.prefix ~pre:(name ^ ".") variable

(* Forgets a variable and its members, which can belong to a record that other names also refer to *)
let forget (flow : flow) (name : string) : flow =
  match flow.variables with
  | None ->
      flow
  | Some variables ->
      let own, others = Map.partition (fun variable _ -> isPartOf name variable) variables in
      let flow = publish {flow with variables= Some own} (fun _ -> true) in
      {flow with variables= Some others}

(* {2 Branches} *)

let joinVariables (context : context) (a : variables) (b : variables) : variables =
  (* The other branch does not follow the member with this name, but it can do it with another one *)
  let one (v : variable) (other : variables) =
    Option.map (fun cell -> {v with value= join v.value (readMember context other cell)}) v.leaf
  in
  Map.merge
    (fun _ in_a in_b ->
      match (in_a, in_b) with
      | Some a, Some b ->
          Some {a with value= join a.value b.value; changed= a.changed || b.changed}
      | Some v, None ->
          one v b
      | None, Some v ->
          one v a
      | None, None ->
          None )
    a b

let joinReachable (context : context) (a : variables option) (b : variables option) : variables option =
  match (a, b) with Some a, Some b -> Some (joinVariables context a b) | None, other | other, None -> other

let mirrored (op : operator) : operator =
  match op with
  | OpLt ->
      OpGt
  | OpGt ->
      OpLt
  | OpLe ->
      OpGe
  | OpGe ->
      OpLe
  | (OpAdd | OpSub | OpMul | OpDiv | OpMod | OpLand | OpLor | OpBor | OpBand | OpBxor | OpLsh | OpRsh | OpEq | OpNe) as
    op ->
      op

let opposite (op : operator) : operator option =
  match op with
  | OpLt ->
      Some OpGe
  | OpGe ->
      Some OpLt
  | OpGt ->
      Some OpLe
  | OpLe ->
      Some OpGt
  | OpEq ->
      Some OpNe
  | OpNe ->
      Some OpEq
  | OpAdd | OpSub | OpMul | OpDiv | OpMod | OpLand | OpLor | OpBor | OpBand | OpBxor | OpLsh | OpRsh ->
      None

(* The values of [a] for which the comparison with some value of [b] can be true, if there are any. When the comparison
   is true the values are numbers, but its opposite can be true because one is not. *)
let narrow (t : type_) (op : operator) ~(is_opposite : bool) (a : value) (b : value) : value option =
  let unit = if isInteger t then 1.0 else 0.0 in
  let nan = is_opposite && a.nan in
  let narrowed =
    match op with
    | OpLt ->
        {a with high= Float.min a.high (b.high -. unit)}
    | OpLe ->
        {a with high= Float.min a.high b.high}
    | OpGt ->
        {a with low= Float.max a.low (b.low +. unit)}
    | OpGe ->
        {a with low= Float.max a.low b.low}
    | OpEq ->
        {a with low= Float.max a.low b.low; high= Float.min a.high b.high}
    | OpAdd | OpSub | OpMul | OpDiv | OpMod | OpLand | OpLor | OpBor | OpBand | OpBxor | OpLsh | OpRsh | OpNe ->
        a
  in
  (* A comparison with something that is not a number does not tell anything about the other value *)
  if is_opposite && b.nan then Some a
  else if narrowed.low <= narrowed.high then Some {narrowed with nan= (match op with OpNe -> a.nan | _ -> nan)}
  else if nan then Some a
  else None

(* {1 Execution} *)

let printExp (e : exp) : string = Pla.print (Print.print_exp ~no_types:true e)

let keyOfExp (fn : string) (e : exp) : string = Printf.sprintf "%s:%i:%s" fn e.loc.start_pos.pos_cnum (printExp e)

let addSite (context : context) (flow : flow) (kind : kind) (e : exp) (valid : bool) : flow =
  match flow.records with
  | Nothing | Ranges | Inputs ->
      flow
  | Checks ->
      let text = printExp e in
      let key = keyOfExp context.fn e in
      let update = function
        | None ->
            Some {kind; fn= context.fn; loc= e.loc; text; valid}
        | Some site ->
            Some {site with valid= site.valid && valid}
      in
      {flow with sites= Map.update key update flow.sites}

let addInput (context : context) (flow : flow) (e : exp) (table : function_def) (values : value list) : flow =
  (* The function of a table calls the original functions, when the compiler evaluates it *)
  let isTable (def : function_def) = Pparser.Ptags.has def.tags "table" in
  let is_evaluated = CCOption.exists isTable (Map.find_opt context.fn context.functions) in
  match (flow.records, values) with
  | Inputs, [value] when isTable table && not is_evaluated ->
      let update = function
        | None ->
            Some {table; call= e.loc; value}
        | Some (input : input) ->
            Some {input with value= join input.value value}
      in
      {flow with inputs= Map.update (keyOfExp context.fn e) update flow.inputs}
  | (Nothing | Checks | Ranges | Inputs), _ ->
      flow

let isLiteral (e : exp) : bool = match e.e with EInt _ | EReal _ | EFixed _ | EBool _ -> true | _ -> false

(* Whether the value can be found without knowing anything about the program *)
let rec isConstant (e : exp) : bool =
  match e.e with EUnOp (_, e) -> isConstant e | EArray elems -> CCList.for_all isConstant elems | _ -> isLiteral e

(* The value of a literal in the generated code *)
let literal (precision : precision) (n : float) : value =
  match precision with Double -> point n | Single -> point (Int32.float_of_bits (Int32.bits_of_float n))

let literalFixed (precision : precision) (n : float) : value =
  match precision with Double -> point n | Single -> point (Float.trunc (n *. 65536.0) /. 65536.0)

(* Whether the expression calls a function that could change a record or an array *)
let rec changesMemory (e : exp) : bool =
  let changes =
    match e.e with
    | ECall {path; args} when Option.is_none (Builtin.of_name path) ->
        CCList.exists (fun (arg : exp) -> Effects.isAggregate arg.t) args
    | _ ->
        false
  in
  changes || fst (Evaluation_order.foldMapChildren (fun found e -> (found || changesMemory e, e)) false e)

(* Whether the value only depends on variables that the functions cannot change *)
let rec isLocal (e : exp) : bool =
  match e.e with
  | EId _ ->
      true
  | EUnOp (_, e) ->
      isLocal e
  | EOp (_, e1, e2) ->
      isLocal e1 && isLocal e2
  | _ ->
      isLiteral e

let nextThreshold (context : context) (n : float) : float =
  Option.value ~default:infinity (CCList.find_opt (fun threshold -> threshold >= n) context.thresholds)

(* The bounds that grow jump to the next constant *)
let widen (context : context) (previous : value) (next : value) : value =
  { low= (if next.low < previous.low then -.nextThreshold context (-.next.low) else previous.low)
  ; high= (if next.high > previous.high then nextThreshold context next.high else previous.high)
  ; nan= previous.nan || next.nan }

let sameVariables (a : variables option) (b : variables option) : bool =
  let same (a : variable) (b : variable) = equal a.value b.value && Bool.equal a.changed b.changed in
  Option.equal (Map.equal same) a b

(* The number of times that the program is repeated before the bounds jump to infinity *)
let max_repetitions = 40

(* The inner loops start again in each iteration of the outer ones, so the time is multiplied in every level *)
let innerRepetitions (repetitions : int) : int = repetitions / 5

let rec eval (context : context) (flow : flow) (e : exp) : flow * value =
  let flow, value = evalExp context flow e in
  let value = checked context value in
  match (flow.records, flow.variables) with
  | Ranges, Some _ when isScalar e.t && not (isLiteral e) ->
      let update = function None -> Some value | Some previous -> Some (join previous value) in
      ({flow with ranges= Map.update (keyOfExp context.fn e) update flow.ranges}, value)
  | (Nothing | Checks | Ranges | Inputs), _ ->
      (flow, value)

and evalList (context : context) (flow : flow) (elems : exp list) : flow * value list =
  CCList.fold_left_map (eval context) flow elems

and evalExp (context : context) (flow : flow) (e : exp) : flow * value =
  match e.e with
  | EBool b ->
      (flow, point (if b then 1.0 else 0.0))
  | EInt n ->
      (flow, point (float_of_int n))
  | EReal n ->
      (flow, literal context.precision n)
  | EFixed n ->
      (flow, literalFixed context.precision n)
  | EUnit | EEmptyValue | EString _ ->
      (flow, anyOf context.growth e.t)
  | EId _ | EMember _ | EIndex _ ->
      let flow = visitPlace context flow e in
      let flow = publishRecords context flow e.t in
      (flow, read context flow e)
  | EUnOp (UOpNeg, e1) ->
      let flow, value = eval context flow e1 in
      let value = negate value in
      (flow, if isWithin value (anyOf context.growth e.t) then value else anyOf context.growth e.t)
  | EUnOp (UOpNot, e1) ->
      let flow, _ = eval context flow e1 in
      (flow, boolean)
  | EOp (((OpLand | OpLor) as op), e1, e2) ->
      let flow, _ = eval context flow e1 in
      let if_true, if_false = outcomes context flow e1 in
      let taken, skipped = match op with OpLand -> (if_true, if_false) | _ -> (if_false, if_true) in
      let after, _ = eval context {flow with variables= taken} e2 in
      ({after with variables= joinReachable context skipped after.variables}, boolean)
  | EOp (op, e1, e2) ->
      let flow, a = eval context flow e1 in
      let flow, b = eval context flow e2 in
      let flow =
        match op with
        | (OpDiv | OpMod) when not (isLiteral e2) ->
            addSite context flow Divisor e (not (contains b 0.0))
        | _ ->
            flow
      in
      let value = operation context.growth op e.t a b in
      let is_square = op = OpMul && Option.is_some (nameOfExp e1) && nameOfExp e1 = nameOfExp e2 in
      (* A product that wraps around can be negative *)
      let wraps = match e.t.t with TReal -> false | _ -> equal value (anyOf context.growth e.t) in
      (flow, if is_square && not wraps then {value with low= Float.max 0.0 value.low} else value)
  | EIf {cond; then_; else_} ->
      let flow, _ = eval context flow cond in
      let if_true, if_false = outcomes context flow cond in
      let after_then, a = eval context {flow with variables= if_true} then_ in
      let after_else, b = eval context {after_then with variables= if_false} else_ in
      let value =
        match (if_true, if_false) with Some _, None -> a | None, Some _ -> b | Some _, Some _ | None, None -> join a b
      in
      ({after_else with variables= joinReachable context after_then.variables after_else.variables}, value)
  | EArray [] ->
      (flow, point 0.0)
  | EArray (first :: rest) ->
      let flow, first = eval context flow first in
      let flow, rest = evalList context flow rest in
      (flow, CCList.fold_left join first rest)
  | ETuple elems ->
      (fst (evalList context flow elems), any_real)
  | ETMember (e1, _) ->
      (fst (eval context flow e1), anyOf context.growth (elementType e.t))
  | ERecord {path; elems} ->
      let flow =
        CCList.fold_left
          (fun flow (name, (elem : exp)) ->
            let flow, value = eval context flow elem in
            if isScalar (elementType elem.t) then store flow (cellOfMember path name) value else flow )
          flow elems
      in
      (flow, any_real)
  | ECall {path; args} ->
      call context flow e path args

(* Evaluates the indices that select a value. The records that contain it are not used as a whole. *)
and visitPlace (context : context) (flow : flow) (e : exp) : flow =
  match e.e with
  | EId _ ->
      flow
  | EMember (e, _) ->
      visitPlace context flow e
  | EIndex {e= array; index} -> (
      let flow = visitPlace context flow array in
      let flow, value = eval context flow index in
      match array.t.t with
      | TArray (size, _) when not (isLiteral index) ->
          addSite context flow Index e (value.low >= 0.0 && value.high < float_of_int size)
      | _ ->
          flow )
  | _ ->
      fst (eval context flow e)

(* The value of a variable, a member, or any element of an array *)
and read (context : context) (flow : flow) (e : exp) : value =
  let cell = cellOfExp context e in
  match (flow.variables, nameOfExp e) with
  | Some variables, Some name when isScalar e.t -> (
    match (e.e, Map.mem name variables, cell) with
    | EId _, false, Some cell when Map.mem cell context.cells ->
        readCell context cell
    | EId _, false, _ ->
        anyOf context.growth e.t
    | _ ->
        readVariable context variables name cell e.t )
  | variables, _ -> (
    match cell with
    | Some cell when isScalar (elementType e.t) ->
        readMember context (Option.value ~default:Map.empty variables) cell
    | _ ->
        anyOf context.growth (elementType e.t) )

and call (context : context) (flow : flow) (e : exp) (path : string) (args : exp list) : flow * value =
  let flow, values = evalList context flow args in
  let t = elementType e.t in
  match Map.find_opt path context.functions with
  | None when Builtin.is_pure_name path || Option.is_some (Builtin.of_name path) || String.equal path "copy" ->
      callBuiltin context flow e path args values
  | None ->
      let flow = callUnknown context flow path args in
      ({flow with stored= storeAnything context flow.stored e.t}, anyOf context.growth t)
  | Some def ->
      let flow = addInput context flow e def values in
      let flow = storeArguments context (publishArguments context flow args) def args values in
      (flow, if isScalar t then resultOf context def values else anyOf context.growth t)

(* The result for the arguments of one call, when it can be found, or the one of all the calls *)
and resultOf (context : context) (def : function_def) (values : value list) : value =
  let result = cellOfResult def.name in
  match Map.find_opt def.name context.simple with
  | Some body when CCList.compare_lengths def.args values = 0 ->
      let add variables (param : param) value = Map.add param.name {value; leaf= None; changed= false} variables in
      let variables = CCList.fold_left2 add Map.empty def.args values in
      let {stored; _} = stmt {context with fn= def.name} {emptyFlow with variables= Some variables} body in
      Option.value ~default:(readCell context result) (Map.find_opt result stored)
  | _ ->
      readCell context result

(* Stores the values that the function receives, and the elements that it stores in the arrays of the caller *)
and storeArguments context flow (def : function_def) (args : exp list) (values : value list) : flow =
  let changes = Effects.changesArgument context.signatures def.name (CCList.length args) in
  let storeOne flow (((param : param), is_changed), ((arg : exp), value)) =
    let cell = cellOfVariable def.name param.name in
    if not (isScalar (elementType param.t)) then flow
    else
      let flow = store flow cell value in
      match cellOfExp context arg with
      | Some target when is_changed && not (isScalar param.t) ->
          store flow target (readCell context cell)
      | _ ->
          flow
  in
  if CCList.compare_lengths def.args args <> 0 then flow
  else CCList.combine (CCList.combine def.args changes) (CCList.combine args values) |> CCList.fold_left storeOne flow

and callBuiltin context flow (e : exp) path args values : flow * value =
  let from = Option.map (fun (arg : exp) -> arg.t) (CCList.head_opt args) in
  match (path, args, values) with
  | "size", [{t= {t= TArray (size, _); _}; _}], _ ->
      (flow, point (float_of_int size))
  | ("copy" | "wrap_array"), _, [value] ->
      (flow, value)
  | "clip", _, [value; low; high] ->
      let valid = value.low >= low.high && value.high <= high.low in
      (addSite context flow Clip e valid, clip value low high)
  | ("min" | "max"), _, [a; b] ->
      let is_decided = a.high <= b.low || b.high <= a.low in
      (addSite context flow MinMax e ((not (a.nan || b.nan)) && is_decided), builtin context.growth path from e.t values)
  | ("list_append" | "list_insert" | "list_set"), list :: _, _ :: rest -> (
    match (cellOfExp context list, CCList.last_opt rest) with
    | Some cell, Some value when isScalar (elementType list.t) ->
        (store flow cell value, anyOf context.growth e.t)
    | _ ->
        (flow, anyOf context.growth e.t) )
  | _ ->
      (flow, builtin context.growth path from e.t values)

(* The other functions can read and change the members of the records that they receive *)
and publishArguments (context : context) (flow : flow) (args : exp list) : flow =
  CCList.fold_left (fun flow (arg : exp) -> publishRecords context flow arg.t) flow args

(* An external function can store anything in the arguments that it changes *)
and callUnknown (context : context) (flow : flow) (path : string) (args : exp list) : flow =
  let changes = Effects.changesArgument context.signatures path (CCList.length args) in
  let changed = CCList.filter_map (fun (arg, is_changed) -> if is_changed then Some arg else None) in
  let changed = changed (CCList.combine args changes) in
  let flow = publishArguments context flow changed in
  CCList.fold_left
    (fun flow (arg : exp) ->
      let flow = {flow with stored= storeAnything context flow.stored arg.t} in
      match cellOfExp context arg with
      | Some cell when (not (isScalar arg.t)) && isScalar (elementType arg.t) ->
          store flow cell (anyOf context.growth (elementType arg.t))
      | _ ->
          flow )
    flow changed

(* The variables when the condition is true and when it is false, after evaluating it *)
and outcomes (context : context) (flow : flow) (cond : exp) : variables option * variables option =
  findOutcomes context ~changes:(changesMemory cond) flow cond

(* [changes] tells that the condition can change the members after they are compared *)
and findOutcomes context ~(changes : bool) (flow : flow) (cond : exp) : variables option * variables option =
  let findOutcomes = findOutcomes context ~changes in
  match (flow.variables, cond.e) with
  | None, _ ->
      (None, None)
  | Some _, EBool b ->
      if b then (flow.variables, None) else (None, flow.variables)
  | Some _, (EUnOp (UOpNot, cond) | ECall {path= "not"; args= [cond]}) ->
      CCPair.swap (findOutcomes flow cond)
  | Some _, EOp (OpLand, e1, e2) ->
      let if_true, if_false = findOutcomes flow e1 in
      let both, second_false = findOutcomes {flow with variables= if_true} e2 in
      (both, joinReachable context if_false second_false)
  | Some _, EOp (OpLor, e1, e2) ->
      let if_true, if_false = findOutcomes flow e1 in
      let second_true, neither = findOutcomes {flow with variables= if_false} e2 in
      (joinReachable context if_true second_true, neither)
  | Some variables, EOp (((OpLt | OpLe | OpGt | OpGe | OpEq | OpNe) as op), e1, e2)
    when isScalar e1.t && ((not changes) || (isLocal e1 && isLocal e2)) ->
      compareOutcomes context flow variables op e1 e2
  | Some _, _ ->
      (flow.variables, flow.variables)

and compareOutcomes context flow (variables : variables) op (e1 : exp) (e2 : exp) : variables option * variables option
    =
  let _, a = eval context {flow with records= Nothing} e1 in
  let _, b = eval context {flow with records= Nothing} e2 in
  let set (e : exp) value variables =
    match (nameOfExp e, value) with
    | _, None ->
        None
    | Some name, Some value when isScalar e.t ->
        let leaf = match e.e with EId _ -> None | _ -> cellOfExp context e in
        let changed = match Map.find_opt name variables with Some v -> v.changed | None -> false in
        Some (Map.add name {value; leaf; changed} variables)
    | _, Some _ ->
        Some variables
  in
  let assume op ~is_opposite =
    Option.bind
      (set e1 (narrow e1.t op ~is_opposite a b) variables)
      (fun variables -> set e2 (narrow e1.t (mirrored op) ~is_opposite b a) variables)
  in
  let isEqual = function OpEq -> true | _ -> false and isDifferent = function OpNe -> true | _ -> false in
  ( assume op ~is_opposite:(isDifferent op)
  , match opposite op with Some op -> assume op ~is_opposite:(not (isEqual op)) | None -> Some variables )

and assign (context : context) (flow : flow) (l : lexp) (value : value) : flow =
  match (l.l, flow.variables) with
  | _, None | LWild, _ ->
      flow
  | LTuple elems, _ ->
      CCList.fold_left
        (fun flow (l : lexp) -> assign context flow l (anyOf context.growth (elementType l.t)))
        flow elems
  | (LId _ | LMember _ | LIndex _), Some variables -> (
      let flow = indices context flow l in
      match (nameOfLexp l, cellOfLexp context l) with
      | Some name, cell when isScalar l.t ->
          let leaf = match l.l with LId _ -> None | _ -> cell in
          {flow with variables= Some (setVariable variables name leaf value)}
      | _, Some cell when isScalar (elementType l.t) ->
          (* An element of an array of records can be the one that has a name *)
          store {flow with variables= Some (updateMembers variables (Some cell) value)} cell value
      | _ ->
          publishRecords context flow l.t )

and indices (context : context) (flow : flow) (l : lexp) : flow =
  match l.l with
  | LWild | LId _ | LTuple _ ->
      flow
  | LMember (l, _) ->
      indices context flow l
  | LIndex {e; index} -> (
      let flow = indices context flow e in
      let flow, value = eval context flow index in
      match e.t.t with
      | TArray (size, _) when not (isLiteral index) ->
          let place = C.eindex ~loc:index.loc (C.eid (Option.value ~default:"_" (nameOfLexp e)) e.t) index l.t in
          addSite context flow Index place (value.low >= 0.0 && value.high < float_of_int size)
      | _ ->
          flow )

and stmt (context : context) (flow : flow) (s : stmt) : flow =
  match (flow.variables, s.s) with
  | None, _ ->
      flow
  | Some _, StmtDecl ({d= DId (name, _); t; _}, init) ->
      let flow, value = match init with Some e -> eval context flow e | None -> (flow, point 0.0) in
      declare context flow name t value
  | Some _, StmtBind (l, e) ->
      let flow, value = eval context flow e in
      assign context flow l value
  | Some _, StmtReturn e ->
      let flow, value = eval context flow e in
      let flow = if isScalar (elementType e.t) then store flow (cellOfResult context.fn) value else flow in
      let flow = publish flow (fun _ -> true) in
      {flow with variables= None}
  | Some _, StmtBlock stmts ->
      CCList.fold_left (stmt context) flow stmts
  | Some _, StmtIf (cond, then_, else_) ->
      let flow, _ = eval context flow cond in
      let if_true, if_false = outcomes context flow cond in
      let after_then = stmt context {flow with variables= if_true} then_ in
      let after_else = CCOption.fold (stmt context) {after_then with variables= if_false} else_ in
      {after_else with variables= joinReachable context after_then.variables after_else.variables}
  | Some _, StmtWhile (cond, body) ->
      loop context flow cond body
  | Some _, StmtSwitch (e, cases, default) ->
      let flow, _ = eval context flow e in
      let bodies = CCList.map snd cases @ Option.to_list default in
      let start = flow.variables in
      let branch (flow, joined) body =
        let after = stmt context {flow with variables= start} body in
        (after, joinReachable context joined after.variables)
      in
      let flow, joined = CCList.fold_left branch (flow, if Option.is_some default then None else start) bodies in
      {flow with variables= joined}

and declare (context : context) (flow : flow) (name : string) (t : type_) (value : value) : flow =
  (* The members that are followed belong to another record *)
  let flow = forget flow name in
  if isScalar t then
    let add variables = Map.add name {value; leaf= None; changed= false} variables in
    {flow with variables= Option.map add flow.variables}
  else if isScalar (elementType t) then store flow (cellOfVariable context.fn name) value
  else flow

and loop (context : context) (flow : flow) (cond : exp) (body : stmt) : flow =
  let iterate (flow : flow) =
    let context = {context with repetitions= innerRepetitions context.repetitions} in
    let flow, _ = eval context flow cond in
    stmt context {flow with variables= fst (outcomes context flow cond)} body
  in
  let widenAll repetitions previous next =
    let context = if repetitions >= context.repetitions then {context with thresholds= []} else context in
    match (previous, next) with
    | Some previous, Some next ->
        let widenOne _ a b =
          match (a, b) with
          | Some (a : variable), Some (b : variable) ->
              Some {b with value= widen context a.value b.value; changed= a.changed || b.changed}
          | _, other ->
              other
        in
        Some (Map.merge widenOne previous next)
    | None, other | other, None ->
        other
  in
  let rec untilStable repetitions (flow : flow) =
    let after = iterate {flow with records= Nothing} in
    let joined = joinReachable context flow.variables after.variables in
    let next = {after with variables= widenAll repetitions flow.variables joined; records= flow.records} in
    if sameVariables flow.variables next.variables then next else untilStable (repetitions + 1) next
  in
  let stable = untilStable 0 flow in
  let last =
    match stable.records with
    | Nothing ->
        stable
    | Checks | Ranges | Inputs ->
        {(iterate stable) with variables= stable.variables}
  in
  let last, _ = eval context last cond in
  {last with variables= snd (outcomes context last cond)}

(* {1 The whole program} *)

let runFunction (context : context) (flow : flow) (def : function_def) (body : stmt) : flow =
  let context = {context with fn= def.name} in
  let addParam variables (param : param) =
    match (variables, Map.find_opt (cellOfVariable def.name param.name) context.cells) with
    | Some variables, Some value when isScalar param.t ->
        Some (Map.add param.name {value; leaf= None; changed= false} variables)
    (* Nothing calls the function *)
    | _, None when isScalar param.t ->
        None
    | _ ->
        variables
  in
  let variables = CCList.fold_left addParam (Some Map.empty) def.args in
  publish (stmt context {flow with variables} body) (fun _ -> true)

type program = {bodies: (function_def * stmt) list; initial: value Map.t}

let step (context : context) (program : program) ~(records : records) : flow =
  let start = {emptyFlow with stored= program.initial; records} in
  CCList.fold_left (fun flow (def, body) -> runFunction context flow def body) start program.bodies

let isStable (cells : value Map.t) (stored : value Map.t) : bool =
  Map.for_all
    (fun cell value ->
      match Map.find_opt cell cells with
      | Some known ->
          isWithin value known && (known.nan || not value.nan)
      | None ->
          false )
    stored

let rec untilStable (context : context) (program : program) (repetitions : int) : context =
  let {stored; _} = step context program ~records:Nothing in
  if isStable context.cells stored then context
  else
    let widening = if repetitions > max_repetitions then {context with thresholds= []} else context in
    let merge _ known value =
      match (known, value) with
      | Some known, Some value ->
          Some (if repetitions < 3 then join known value else widen widening known (join known value))
      | None, other | other, None ->
          other
    in
    untilStable {context with cells= Map.merge merge context.cells stored} program (repetitions + 1)

(* What is stored when the cells are known is usually another solution, which can be smaller. The bounds of the loops can
   jump differently, so it is checked. *)
let rec refine (context : context) (program : program) (repetitions : int) : context =
  let {stored; _} = step context program ~records:Nothing in
  let refined = {context with cells= stored} in
  if repetitions = 0 || not (isStable stored (step refined program ~records:Nothing).stored) then context
  else refine refined program (repetitions - 1)

(* The constants of the program and some powers of two *)
let findThresholds (bodies : (function_def * stmt) list) : float list =
  let literal acc (e : exp) =
    match e.e with
    | EInt n ->
        float_of_int n :: float_of_int (-n) :: acc
    | EReal n | EFixed n ->
        n :: -.n :: acc
    | _ ->
        acc
  in
  let literals = CCList.fold_left (fun acc (_, body) -> Effects.foldExpressions literal acc body) [] bodies in
  let powers = CCList.map (fun n -> Float.pow 2.0 (float_of_int n)) [0; 1; 2; 4; 8; 12; 16; 24; 31; 40; 64] in
  CCList.sort_uniq ~cmp:Float.compare (CCList.flat_map (fun n -> [n; -.n]) (0.0 :: 2147483647.0 :: powers) @ literals)

(* The record types that are inside of each one, including itself *)
let findInside (prog : prog) : Set.t Map.t =
  let types =
    CCList.fold_left
      (fun acc (top : top_stmt) -> match top.top with TopType {path; members} -> Map.add path members acc | _ -> acc)
      Map.empty prog
  in
  let rec visit found path =
    if Set.mem path found then found
    else
      CCList.fold_left
        (fun found (_, t, _, _) -> match (elementType t).t with TStruct {path; _} -> visit found path | _ -> found)
        (Set.add path found) (Map.get_or ~default:[] path types)
  in
  Map.mapi (fun path _ -> visit Set.empty path) types

(* The functions that the user of the generated code can call *)
let findEntries (bodies : (function_def * stmt) list) : function_def list =
  let defs = CCList.map fst bodies in
  let called acc (e : exp) = match e.e with ECall {path; _} -> Set.add path acc | _ -> acc in
  let all_called = CCList.fold_left (fun acc (_, body) -> Effects.foldExpressions called acc body) Set.empty bodies in
  let contextOf (def : function_def) =
    match def.args with {t= {t= TStruct {path; _}; _}; _} :: _ -> Some path | _ -> None
  in
  let root_contexts =
    CCList.filter_map (fun (def : function_def) -> if def.info.is_root then contextOf def else None) defs
  in
  let isRoot (def : function_def) =
    def.info.is_root || CCOption.exists (fun path -> CCList.mem ~eq:String.equal path root_contexts) (contextOf def)
  in
  if CCList.exists isRoot defs then CCList.filter (fun def -> isRoot def || not (Set.mem def.name all_called)) defs
  else defs

let findMembers (prog : prog) : type_ Map.t =
  let addMembers path cells (name, t, _, _) =
    let t = elementType t in
    if isScalar t then Map.add (cellOfMember path name) t cells else cells
  in
  CCList.fold_left
    (fun cells (top : top_stmt) ->
      match top.top with
      | TopType {path; members} ->
          CCList.fold_left (addMembers path) cells members
      | TopFunction _ | TopExternal _ | TopAlias _ | TopConstant _ ->
          cells )
    Map.empty prog

(* The bodies of the placeholders are replaced later *)
let findBodies (prog : prog) : (function_def * stmt) list =
  let bodyOf (top : top_stmt) =
    match top.top with
    | TopFunction (def, body) when not (Pparser.Ptags.has def.tags "placeholder") ->
        Some (def, body)
    | TopFunction _ | TopExternal _ | TopType _ | TopAlias _ | TopConstant _ ->
        None
  in
  CCList.filter_map bodyOf prog

let constantCells (context : context) (prog : prog) : value Map.t =
  CCList.fold_left
    (fun cells (top : top_stmt) ->
      match top.top with
      | TopConstant (name, _, _, e, _) when isScalar (elementType e.t) ->
          let value = if isConstant e then snd (eval context emptyFlow e) else anyOf context.growth (elementType e.t) in
          Map.add name value cells
      | TopConstant _ | TopFunction _ | TopExternal _ | TopType _ | TopAlias _ ->
          cells )
    Map.empty prog

(* The user of the generated code can give any value to an argument, except to the state of the functions *)
let entryCells (context : context) (cells : value Map.t) (def : function_def) : value Map.t =
  let isState (param : param) = String.equal param.name Env.context_name in
  CCList.fold_left
    (fun cells (param : param) ->
      let value = checked context (anyOf context.growth (elementType param.t)) in
      let cells = Map.add (cellOfVariable def.name param.name) value cells in
      if isState param then cells else storeAnything context cells param.t )
    cells def.args

(* The functions that only use their arguments, which are numbers. The ones with loops or calls to other functions of the
   program are not included, since the time would be multiplied in every level. *)
let findSimple (bodies : (function_def * stmt) list) : stmt Map.t =
  let functions = Set.of_list (CCList.map (fun ((def : function_def), _) -> def.name) bodies) in
  let calls found (e : exp) = found || match e.e with ECall {path; _} -> Set.mem path functions | _ -> false in
  let rec hasLoops (s : stmt) =
    match s.s with
    | StmtWhile _ ->
        true
    | StmtBlock stmts ->
        CCList.exists hasLoops stmts
    | StmtIf (_, then_, else_) ->
        hasLoops then_ || CCOption.exists hasLoops else_
    | StmtSwitch (_, cases, default) ->
        CCList.exists (fun (_, body) -> hasLoops body) cases || CCOption.exists hasLoops default
    | StmtDecl _ | StmtBind _ | StmtReturn _ ->
        false
  in
  let isSimple ((def : function_def), body) =
    isScalar (snd def.t)
    && CCList.for_all (fun (param : param) -> isScalar param.t) def.args
    && (not (hasLoops body))
    && not (Effects.foldExpressions calls false body)
  in
  CCList.filter isSimple bodies |> CCList.map (fun ((def : function_def), body) -> (def.name, body)) |> Map.of_list

let analyze ?(growth = ToConstants) (certainty : certainty) (precision : precision) (records : records) (prog : prog) :
    flow =
  let bodies = findBodies prog in
  let context =
    { cells= Map.empty
    ; signatures= Effects.signatures prog
    ; functions= Map.of_list (CCList.map (fun ((def : function_def), _) -> (def.name, def)) bodies)
    ; simple= findSimple bodies
    ; inside= findInside prog
    ; members= findMembers prog
    ; thresholds= (match growth with ToConstants -> findThresholds bodies | ToInfinity -> [])
    ; growth
    ; certainty
    ; precision
    ; repetitions= max_repetitions
    ; fn= "" }
  in
  (* The members of the records start with zeros *)
  let zeros =
    Map.fold (fun cell _ cells -> Map.add cell (point 0.0) cells) context.members (constantCells context prog)
  in
  let initial = CCList.fold_left (entryCells context) zeros (findEntries bodies) in
  let program = {bodies; initial} in
  let context = refine (untilStable {context with cells= initial} program 0) program 3 in
  step context program ~records

(* {1 Test of the ranges} *)

let limit (prog : prog) : prog =
  let ranges = (analyze Strict Double Ranges prog).ranges in
  let limited fn (e : exp) (changed : exp) =
    let number n = match e.t.t with TReal -> C.ereal n | _ -> {(C.eint (int_of_float n)) with t= e.t} in
    match (e.t.t, Map.find_opt (keyOfExp fn e) ranges) with
    | (TInt | TInt16 | TReal), Some {low; high; _} when Float.is_finite low && Float.is_finite high ->
        C.ecall ~loc:e.loc "clip" [changed; number low; number high] e.t
    | _ ->
        changed
  in
  (* The original expression is needed to find its range *)
  let rec exp fn (e : exp) = limited fn e (snd (Evaluation_order.foldMapChildren (fun () e -> ((), exp fn e)) () e)) in
  let rec stmt fn (s : stmt) =
    let stmt = stmt fn and exp = exp fn in
    match s.s with
    | StmtDecl (d, e) ->
        {s with s= StmtDecl (d, Option.map exp e)}
    | StmtBind (l, e) ->
        {s with s= StmtBind (l, exp e)}
    | StmtReturn e ->
        {s with s= StmtReturn (exp e)}
    | StmtBlock stmts ->
        {s with s= StmtBlock (CCList.map stmt stmts)}
    | StmtIf (cond, then_, else_) ->
        {s with s= StmtIf (exp cond, stmt then_, Option.map stmt else_)}
    | StmtWhile (cond, body) ->
        {s with s= StmtWhile (exp cond, stmt body)}
    | StmtSwitch (e, cases, default) ->
        let cases = CCList.map (fun (value, body) -> (value, stmt body)) cases in
        {s with s= StmtSwitch (exp e, cases, Option.map stmt default)}
  in
  CCList.map
    (fun (top : top_stmt) ->
      match top.top with
      | TopFunction (def, body) ->
          {top with top= TopFunction (def, stmt def.name body)}
      | TopExternal _ | TopType _ | TopAlias _ | TopConstant _ ->
          top )
    prog

(* {1 Inputs of the tables} *)

let tableInputs (prog : prog) : input list =
  let {inputs; _} = analyze ~growth:ToInfinity WithoutNan Single Inputs prog in
  CCList.map snd (Map.to_list inputs)

(* {1 Report} *)

let kindName = function
  | Clip ->
      "clips that do nothing"
  | MinMax ->
      "min and max with a known result"
  | Index ->
      "indices always in range"
  | Divisor ->
      "divisors never zero"

type verdict = Always | IfNumbers  (** when all the reals are numbers *) | Unknown

type check = {verdict: verdict; site: site}

(* A check has to be valid with both precisions. One that is reached with only one of them depends on that one. *)
let findSites (certainty : certainty) (prog : prog) : site Map.t =
  let sites precision = (analyze certainty precision Checks prog).sites in
  let merge _ a b =
    match (a, b) with
    | Some a, Some b ->
        Some {a with valid= a.valid && b.valid}
    | Some a, None ->
        Some a
    | None, b ->
        b
  in
  Map.merge merge (sites Single) (sites Double)

let findChecks (prog : prog) : check list =
  let without_nan = findSites WithoutNan prog in
  let check (key, (site : site)) =
    if site.valid then {verdict= Always; site}
    else
      match Map.find_opt key without_nan with
      | Some {valid= true; _} ->
          {verdict= IfNumbers; site}
      | Some {valid= false; _} | None ->
          {verdict= Unknown; site}
  in
  CCList.map check (Map.to_list (findSites Strict prog))

let verdictName = function Always -> "always" | IfNumbers -> "without NaN" | Unknown -> "no"

let isKind (a : kind) (b : kind) : bool =
  match (a, b) with
  | Clip, Clip | MinMax, MinMax | Index, Index | Divisor, Divisor ->
      true
  | (Clip | MinMax | Index | Divisor), _ ->
      false

let printCheck ({verdict; site} : check) : string =
  Printf.sprintf "%-11s  %s:%i  %s  %s" (verdictName verdict) site.loc.start_pos.pos_fname site.loc.start_pos.pos_lnum
    site.fn (CCString.take 160 site.text)

let report (prog : prog) : string =
  let checks = findChecks prog in
  let section kind =
    let checks = CCList.filter (fun check -> isKind check.site.kind kind) checks in
    let always = CCList.count (fun check -> match check.verdict with Always -> true | _ -> false) checks in
    let if_numbers = CCList.count (fun check -> match check.verdict with IfNumbers -> true | _ -> false) checks in
    Printf.sprintf "%s: %i of %i, and %i more if there are no NaN" (kindName kind) always (CCList.length checks)
      if_numbers
    :: CCList.map printCheck checks
  in
  String.concat "\n" (CCList.flat_map section [Clip; MinMax; Index; Divisor])
