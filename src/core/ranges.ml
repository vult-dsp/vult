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

(* Finds the indices that are always out of the range of their array, the divisions that are always by zero and
   the shifts whose number of positions is always out of range.

   The body of each function is followed with an interval for every local integer variable: the values it
   can have at that point. The conditions of 'if' and 'while' narrow the intervals. A value is only
   reported when none of its possible values is valid, so the code is wrong if it is ever reached.

   A loop whose condition is known is followed iteration by iteration, which gives the exact value of its
   counter. When the condition is not known, or after too many steps, the loop is replaced by intervals
   that contain the values of all its iterations. In one iteration the value of a condition may depend on the
   counter in a way that is not known, so a value found under it is only reported if it is wrong in all of them.

   The memory variables are not followed, since other functions can change them. The literal indices are
   checked in [Lint]. *)

open Util
open Typed
module Map = Maps.Map
module Set = Maps.Set

(* {1 Intervals} *)

type interval = {low: int; high: int}

let min_int32 = -0x80000000

let max_int32 = 0x7FFFFFFF

let any : interval = {low= min_int32; high= max_int32}

(* The integers wrap around, so a result that does not fit can be anything *)
let make (low : int) (high : int) : interval = if low < min_int32 || high > max_int32 then any else {low; high}

let exactly (n : int) : interval = make n n

let join (a : interval) (b : interval) : interval = {low= min a.low b.low; high= max a.high b.high}

(* The bounds that keep growing are replaced by the largest ones, so the loops reach a fixed point *)
let widen (previous : interval) (next : interval) : interval =
  { low= (if next.low < previous.low then min_int32 else previous.low)
  ; high= (if next.high > previous.high then max_int32 else previous.high) }

let hull (first : int) (rest : int list) : interval =
  make (CCList.fold_left min first rest) (CCList.fold_left max first rest)

let combine (op : int -> int -> int) (a : interval) (b : interval) : interval =
  hull (op a.low b.low) [op a.low b.high; op a.high b.low; op a.high b.high]

let negate (a : interval) : interval = make (-a.high) (-a.low)

(* The result has the sign of the dividend *)
let modulo (a : interval) (b : interval) : interval =
  if b.low <= 0 then any
  else if a.low = a.high && b.low = b.high then exactly (a.low mod b.low)
  else
    let largest = b.high - 1 in
    {low= (if a.low >= 0 then 0 else max a.low (-largest)); high= (if a.high <= 0 then 0 else min a.high largest)}

let bitAnd (a : interval) (b : interval) : interval =
  match (a.low >= 0, b.low >= 0) with
  | _ when a.low = a.high && b.low = b.high ->
      exactly (a.low land b.low)
  | true, true ->
      {low= 0; high= min a.high b.high}
  | true, false ->
      {low= 0; high= a.high}
  | false, true ->
      {low= 0; high= b.high}
  | false, false ->
      any

let binary (op : string) (a : interval) (b : interval) : interval =
  match op with
  | "+" ->
      combine ( + ) a b
  | "-" ->
      combine ( - ) a b
  | "*" ->
      combine ( * ) a b
  | "/" when b.low > 0 ->
      combine ( / ) a b
  | "%" ->
      modulo a b
  | "&" ->
      bitAnd a b
  | ">>" when b.low >= 0 && b.high < 32 ->
      combine ( asr ) a b
  | _ ->
      any

(* {1 Expressions} *)

(* The local integer variables with their possible values *)
type variables = interval Map.t

let arraySize (t : type_) : int option =
  match t.tx with TEComposed ("array", [_; {tx= TESize size; _}]) -> Some size | _ -> None

let isInt (t : type_) : bool = match t.tx with TEId {id= "int"; n= None; _} -> true | _ -> false

let rec eval (variables : variables) (e : exp) : interval =
  match e.e with
  | EInt n ->
      exactly n
  | EId name ->
      Option.value ~default:any (Map.find_opt name variables)
  | EUnOp ("-", e) when isInt e.t ->
      negate (eval variables e)
  | EOp (op, e1, e2) when isInt e.t ->
      binary op (eval variables e1) (eval variables e2)
  | EIf {then_; else_; _} when isInt e.t ->
      join (eval variables then_) (eval variables else_)
  | ECall {path= {id; n= None; _}; args; _} when isInt e.t ->
      evalBuiltin variables id args
  | _ ->
      any

and evalBuiltin (variables : variables) (name : string) (args : exp list) : interval =
  match (name, args) with
  | "size", [array] ->
      Option.fold ~none:{any with low= 0} ~some:exactly (arraySize array.t)
  | "int", [value] when isInt value.t ->
      eval variables value
  | "min", [a; b] ->
      let a, b = (eval variables a, eval variables b) in
      {low= min a.low b.low; high= min a.high b.high}
  | "max", [a; b] ->
      let a, b = (eval variables a, eval variables b) in
      {low= max a.low b.low; high= max a.high b.high}
  | "clip", [value; low; high] ->
      let value, low, high = (eval variables value, eval variables low, eval variables high) in
      if low.high > high.low then any
      else {low= min high.low (max value.low low.low); high= min high.high (max value.high low.high)}
  | _ ->
      any

(* {1 Conditions} *)

let opposite (op : string) : string option =
  match op with
  | "<" ->
      Some ">="
  | ">=" ->
      Some "<"
  | ">" ->
      Some "<="
  | "<=" ->
      Some ">"
  | "==" ->
      Some "<>"
  | "<>" ->
      Some "=="
  | _ ->
      None

(* The operator of the comparison with its operands exchanged *)
let mirrored (op : string) : string = match op with "<" -> ">" | ">" -> "<" | "<=" -> ">=" | ">=" -> "<=" | op -> op

(* The values of [a] that can satisfy the comparison with some value of [b], if there are any *)
let narrow (op : string) (a : interval) (b : interval) : interval option =
  let narrowed =
    match op with
    | "<" ->
        {a with high= min a.high (b.high - 1)}
    | "<=" ->
        {a with high= min a.high b.high}
    | ">" ->
        {a with low= max a.low (b.low + 1)}
    | ">=" ->
        {a with low= max a.low b.low}
    | "==" ->
        {low= max a.low b.low; high= min a.high b.high}
    | "<>" when b.low = b.high && a.low = b.low ->
        {a with low= a.low + 1}
    | "<>" when b.low = b.high && a.high = b.low ->
        {a with high= a.high - 1}
    | _ ->
        a
  in
  if narrowed.low > narrowed.high then None else Some narrowed

let narrowVariable (variables : variables) (e : exp) (value : interval) : variables =
  match e.e with EId name when Map.mem name variables -> Map.add name value variables | _ -> variables

let joinVariables (a : variables) (b : variables) : variables =
  Map.merge (fun _ a b -> match (a, b) with Some a, Some b -> Some (join a b) | (Some _ | None), _ -> None) a b

let joinReachable (a : variables option) (b : variables option) : variables option =
  match (a, b) with Some a, Some b -> Some (joinVariables a b) | None, other | other, None -> other

(* The variables when a condition is true and when it is false, or nothing if it cannot have that value *)
type outcomes = {if_true: variables option; if_false: variables option}

let exchange ({if_true; if_false} : outcomes) : outcomes = {if_true= if_false; if_false= if_true}

let compareOperands (variables : variables) (op : string) (e1 : exp) (e2 : exp) : variables option =
  let a, b = (eval variables e1, eval variables e2) in
  match (narrow op a b, narrow (mirrored op) b a) with
  | Some a, Some b ->
      Some (narrowVariable (narrowVariable variables e1 a) e2 b)
  | None, _ | _, None ->
      None

(* Both outcomes are found at the same time, so each operand is visited once *)
let rec outcomes (variables : variables) (cond : exp) : outcomes =
  let after variables cond =
    Option.fold ~none:{if_true= None; if_false= None} ~some:(fun variables -> outcomes variables cond) variables
  in
  match cond.e with
  | EBool value ->
      if value then {if_true= Some variables; if_false= None} else {if_true= None; if_false= Some variables}
  | EUnOp ("not", cond) | ECall {path= {id= "not"; n= None; _}; args= [cond]; _} ->
      exchange (outcomes variables cond)
  | EOp ("&&", e1, e2) ->
      let first = outcomes variables e1 in
      let second = after first.if_true e2 in
      {second with if_false= joinReachable first.if_false second.if_false}
  | EOp ("||", e1, e2) ->
      let first = outcomes variables e1 in
      let second = after first.if_false e2 in
      {second with if_true= joinReachable first.if_true second.if_true}
  | EOp (op, e1, e2) when isInt e1.t ->
      let if_false =
        Option.fold ~none:(Some variables) ~some:(fun op -> compareOperands variables op e1 e2) (opposite op)
      in
      {if_true= compareOperands variables op e1 e2; if_false}
  | _ ->
      {if_true= Some variables; if_false= Some variables}

(* The variables when the condition has the given value, or nothing if it cannot have it *)
let assume (variables : variables) (cond : exp) (value : bool) : variables option =
  let {if_true; if_false} = outcomes variables cond in
  if value then if_true else if_false

(* {1 Statements} *)

module Positions = CCSet.Make (struct
  type t = int * int

  let compare = CCPair.compare Int.compare Int.compare
end)

let position (loc : Loc.t) : int * int = (loc.start_pos.pos_cnum, loc.end_pos.pos_cnum)

(* A value that is out of range. The messages are for the values that are always wrong, and for the ones that
   are wrong in some iteration of a loop. *)
type finding = {code: Error.code; loc: Loc.t; always: string; sometimes: string; certain: bool}

(* [reachable] has the variables, or nothing in the code that cannot be reached. [steps] is the number of
   statements that can still be followed, which limits the time spent in the loops. *)
type state =
  { reachable: variables option
  ; steps: int
  ; loops: int  (** the number of loops around the code *)
  ; unknown: bool  (** the code is under a condition that is not known *)
  ; left: bool  (** a return under a condition that is not known was found before *)
  ; findings: finding list
  ; valid: Positions.t  (** where a value was valid at least once *) }

(* The functions that can change a variable passed as argument *)
type context = {externals: Set.t}

let max_steps = 20000

(* The time to find the values of nested loops is multiplied in each level, so the ones that are deeper are not
   followed *)
let max_loops = 5

(* A bound that is close to the limits of the integers only says that the value is not known *)
let describe ({low; high} : interval) : string =
  if low = high then Printf.sprintf "is %i" low
  else if low <= min_int32 / 2 then Printf.sprintf "is at most %i" high
  else if high >= max_int32 / 2 then Printf.sprintf "is at least %i" low
  else Printf.sprintf "is between %i and %i" low high

(* Whether the current iteration reaches the code for sure *)
let isCertain (state : state) : bool = not (state.unknown || state.left)

let accept (state : state) (loc : Loc.t) : state = {state with valid= Positions.add (position loc) state.valid}

let report (state : state) (code : Error.code) (loc : Loc.t) ~(always : string) ~(sometimes : string) : state =
  let isSame (finding : finding) = Loc.isSameLoc finding.loc loc in
  match CCList.find_opt isSame state.findings with
  | None ->
      {state with findings= {code; loc; always; sometimes; certain= isCertain state} :: state.findings}
  | Some {certain= false; _} when isCertain state ->
      let update finding = if isSame finding then {code; loc; always; sometimes; certain= true} else finding in
      {state with findings= CCList.map update state.findings}
  | Some _ ->
      state

let checkIndex (variables : variables) (array_t : type_) (index : exp) (state : state) : state =
  match (index.e, arraySize array_t) with
  | (EInt _ | EUnOp ("-", {e= EInt _; _})), _ | _, None ->
      state
  | _, Some size ->
      let ({low; high} as value) = eval variables index in
      if high >= 0 && low < size then accept state index.loc
      else
        let msg =
          Printf.sprintf "The index %s here, out of range: the size of the array is %i." (describe value) size
        in
        report state IndexOutOfRange index.loc ~always:msg ~sometimes:msg

let isZero (variables : variables) (e : exp) : bool =
  match e.e with EReal n | EFixed n -> n = 0.0 | _ -> isInt e.t && eval variables e = {low= 0; high= 0}

let checkOperands (variables : variables) (op : string) (e2 : exp) (state : state) : state =
  match op with
  | ("/" | "%") when isZero variables e2 ->
      report state DivisionByZero e2.loc ~always:"This division is always by zero."
        ~sometimes:"This division is by zero in one of the iterations of the loop."
  | "/" | "%" ->
      accept state e2.loc
  | "<<" | ">>" ->
      let ({low; high} as value) = eval variables e2 in
      if high >= 0 && low < 32 then accept state e2.loc
      else
        let msg =
          Printf.sprintf
            "The number of positions %s, but it has to be between 0 and 31. Only its lowest five bits are used."
            (describe value)
        in
        report state ShiftCount e2.loc ~always:msg ~sometimes:msg
  | _ ->
      state

let rec checkExp (variables : variables) (state : state) (e : exp) : state =
  (* [other] is the outcome that skips the expression *)
  let checkIf outcome other (state : state) e =
    match outcome with
    | None ->
        state
    | Some variables ->
        let checked = checkExp variables {state with unknown= state.unknown || Option.is_some other} e in
        {checked with unknown= state.unknown}
  in
  match e.e with
  | EOp ("&&", e1, e2) ->
      let {if_true; if_false} = outcomes variables e1 in
      checkIf if_true if_false (checkExp variables state e1) e2
  | EOp ("||", e1, e2) ->
      let {if_true; if_false} = outcomes variables e1 in
      checkIf if_false if_true (checkExp variables state e1) e2
  | EIf {cond; then_; else_} ->
      let {if_true; if_false} = outcomes variables cond in
      let state = checkIf if_true if_false (checkExp variables state cond) then_ in
      checkIf if_false if_true state else_
  | _ ->
      let state =
        match e.e with
        | EIndex {e; index} ->
            checkIndex variables e.t index state
        | EOp (op, _, e2) ->
            checkOperands variables op e2 state
        | _ ->
            state
      in
      fst (foldMapExpChildren (fun state e -> (checkExp variables state e, e)) state e)

let rec checkLexp (variables : variables) (state : state) (l : lexp) : state =
  let state = match l.l with LIndex {e; index} -> checkIndex variables e.t index state | _ -> state in
  let exp state e = (checkExp variables state e, e) in
  let lexp state l = (checkLexp variables state l, l) in
  fst (foldMapLexpChildren ~exp ~lexp state l)

(* The variables that are passed to an external function *)
let rec changedByCalls (context : context) (names : Set.t) (e : exp) : Set.t =
  let addName names (arg : exp) = match arg.e with EId name -> Set.add name names | _ -> names in
  let names =
    match e.e with
    | ECall {path; args; _} when Set.mem (pathString path) context.externals ->
        CCList.fold_left addName names args
    | _ ->
        names
  in
  fst (foldMapExpChildren (fun names e -> (changedByCalls context names e, e)) names e)

let forget (names : Set.t) (variables : variables) : variables =
  Set.fold
    (fun name variables -> if Map.mem name variables then Map.add name any variables else variables)
    names variables

let assign (variables : variables) (name : string) (value : interval) : variables =
  if Map.mem name variables then Map.add name value variables else variables

let rec bind (before : variables) (variables : variables) (l : lexp) (value : exp option) : variables =
  match (l.l, value) with
  | LId name, _ ->
      assign variables name (Option.fold ~none:any ~some:(eval before) value)
  | LTuple targets, Some {e= ETuple values; _} when CCList.compare_lengths targets values = 0 ->
      CCList.fold_left2 (fun variables l value -> bind before variables l (Some value)) variables targets values
  | LTuple targets, _ ->
      CCList.fold_left (fun variables l -> bind before variables l None) variables targets
  | (LWild | LMember _ | LIndex _), _ ->
      variables

let rec declare (add : string -> variables -> variables) (variables : variables) (d : dexp) : variables =
  match d.d with
  | DWild ->
      variables
  | DId (name, _) ->
      add name variables
  | DTuple elems ->
      CCList.fold_left (declare add) variables elems

let rec declaredNames (names : string list) (d : dexp) : string list =
  match d.d with
  | DWild ->
      names
  | DId (name, _) ->
      name :: names
  | DTuple elems ->
      CCList.fold_left declaredNames names elems

(* Checks the expression and leaves the variables that are known after evaluating it *)
let evaluate (context : context) (state : state) (e : exp) : state =
  match state.reachable with
  | None ->
      state
  | Some variables ->
      let state = checkExp variables state e in
      if Set.is_empty context.externals then state
      else {state with reachable= Some (forget (changedByCalls context Set.empty e) variables)}

let outcomesIn (state : state) (cond : exp) : outcomes =
  Option.fold ~none:{if_true= None; if_false= None} ~some:(fun variables -> outcomes variables cond) state.reachable

let rec stmt (context : context) (state : state) (s : stmt) : state =
  match state.reachable with
  | None ->
      state
  | Some variables -> (
      let state = {state with steps= max 0 (state.steps - 1)} in
      match s.s with
      | StmtVal d ->
          {state with reachable= Some (declare (fun name -> Map.add name any) variables d)}
      | StmtMem (d, _) ->
          {state with reachable= Some (declare Map.remove variables d)}
      | StmtBind (l, e) ->
          let state = checkLexp variables (evaluate context state e) l in
          let update after = bind variables after l (Some e) in
          {state with reachable= Option.map update state.reachable}
      | StmtReturn e ->
          {(evaluate context state e) with reachable= None; left= state.left || state.unknown}
      | StmtBlock stmts ->
          let state = CCList.fold_left (stmt context) state stmts in
          {state with reachable= Option.map (closeBlock variables stmts) state.reachable}
      | StmtIf (cond, then_, else_) ->
          let state = evaluate context state cond in
          let {if_true; if_false} = outcomesIn state cond in
          let unknown = state.unknown || (Option.is_some if_true && Option.is_some if_false) in
          let after_then = stmt context {state with reachable= if_true; unknown} then_ in
          let start_else = {after_then with reachable= if_false} in
          let after_else = Option.fold ~none:start_else ~some:(stmt context start_else) else_ in
          {after_else with reachable= joinReachable after_then.reachable after_else.reachable; unknown= state.unknown}
      | StmtWhile (cond, body) ->
          (* What is not known before the outermost loop is the same in all its iterations *)
          let start = if state.loops > 0 then state else {state with unknown= false; left= false} in
          let after = loop context {start with loops= state.loops + 1} cond body in
          {after with loops= state.loops; unknown= state.unknown; left= state.left || after.left} )

(* The variables declared in the block are replaced by the ones that they were hiding *)
and closeBlock (before : variables) (stmts : stmt list) (after : variables) : variables =
  let declared =
    CCList.fold_left
      (fun names (s : stmt) -> match s.s with StmtVal d | StmtMem (d, _) -> declaredNames names d | _ -> names)
      [] stmts
  in
  let restore after name =
    match Map.find_opt name before with Some value -> Map.add name value after | None -> Map.remove name after
  in
  CCList.fold_left restore after declared

and loop (context : context) (state : state) (cond : exp) (body : stmt) : state =
  let state = evaluate context state cond in
  match outcomesIn state cond with
  | {if_true= None; if_false} ->
      {state with reachable= if_false}
  | {if_true= Some _; if_false= None} when state.steps > 0 ->
      loop context (stmt context state body) cond body
  | {if_true= Some _; _} ->
      let values variables =
        if state.loops > max_loops then Map.map (fun _ -> any) variables
        else allIterations context state cond body variables
      in
      let state = {state with reachable= Option.map values state.reachable} in
      let {if_true; if_false} = outcomesIn state cond in
      let iteration = stmt context {(evaluate context state cond) with reachable= if_true; unknown= true} body in
      {iteration with reachable= if_false; unknown= state.unknown}

(* The values that the variables can have at the start of any iteration *)
and allIterations (context : context) (state : state) (cond : exp) (body : stmt) (variables : variables) : variables =
  let start = {state with steps= 0; reachable= assume variables cond true} in
  match (stmt context start body).reachable with
  | None ->
      variables
  | Some after ->
      let next =
        Map.mapi
          (fun name value -> widen value (join value (Option.value ~default:any (Map.find_opt name after))))
          variables
      in
      if Map.equal ( = ) next variables then variables else allIterations context state cond body next

(* {1 Programs} *)

(* Whether the function has something to check, as most functions do not: an index that is not a literal, or an
   operand that is not a valid literal *)
let needsCheck (body : stmt) : bool =
  let isComputed (index : exp) = match index.e with EInt _ | EUnOp ("-", {e= EInt _; _}) -> false | _ -> true in
  let rec exp found (e : exp) =
    if found then (found, e)
    else
      match e.e with
      | EIndex {index; _} when isComputed index ->
          (true, e)
      | EOp (("/" | "%"), _, {e= EReal n | EFixed n; _}) when n = 0.0 ->
          (true, e)
      | EOp (("/" | "%"), _, ({e= d; _} as e2)) when isInt e2.t && (isComputed e2 || d = EInt 0) ->
          (true, e)
      | EOp (("<<" | ">>"), _, {e= EInt n; _}) when n >= 0 && n < 32 ->
          foldMapExpChildren exp found e
      | EOp (("<<" | ">>"), _, _) ->
          (true, e)
      | _ ->
          foldMapExpChildren exp found e
  in
  let rec lexp found (l : lexp) =
    if found then (found, l)
    else
      match l.l with
      | LIndex {index; _} when isComputed index ->
          (true, l)
      | _ ->
          foldMapLexpChildren ~exp ~lexp found l
  in
  let rec stmt found (s : stmt) = if found then (found, s) else foldMapStmtChildren ~exp ~lexp ~stmt found s in
  fst (stmt false body)

let warningOf (valid : Positions.t) ({code; loc; always; sometimes; certain} : finding) : Error.warning option =
  let is_valid_once = Positions.mem (position loc) valid in
  if is_valid_once && not certain then None
  else Some (Error.makeWarning code (if is_valid_once then sometimes else always) loc)

let rec checkFunction (context : context) (warnings : Error.warning list) ((def, body) : function_def * stmt) :
    Error.warning list =
  let warnings =
    if needsCheck body then
      let integers = CCList.filter (fun (arg : arg) -> isInt arg.t) def.args in
      let variables =
        CCList.fold_left (fun variables (arg : arg) -> Map.add arg.name any variables) Map.empty integers
      in
      let start =
        { reachable= Some variables
        ; steps= max_steps
        ; loops= 0
        ; unknown= false
        ; left= false
        ; findings= []
        ; valid= Positions.empty }
      in
      let {findings; valid; _} = stmt context start body in
      CCList.filter_map (warningOf valid) findings @ warnings
    else warnings
  in
  Option.fold ~none:warnings ~some:(checkFunction context warnings) def.next

(** The values that are always out of range. The types of the program must be resolved. *)
let check (stmts : top_stmt list) : Error.warning list =
  let externals =
    CCList.filter_map
      (fun (s : top_stmt) -> match s.top with TopExternal (def, _) -> Some (pathString def.name) | _ -> None)
      stmts
    |> Set.of_list
  in
  CCList.fold_left
    (fun warnings (s : top_stmt) ->
      match s.top with
      | TopFunction (def, body) ->
          checkFunction {externals} warnings (def, body)
      | TopExternal _ | TopType _ | TopAlias _ | TopEnum _ | TopConstant _ | TopGenericPlaceholder _ ->
          warnings )
    [] stmts
