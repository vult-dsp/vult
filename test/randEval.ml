(* Random programs that can be evaluated, used by [PassSemantics] to find passes that change the results.

   The programs always end, never fail and do not depend on how the reals are rounded:
   - the loops have a fixed number of iterations, and the indices are always in range
   - the reals of the functions that return an integer are multiples of a small power of two, so all their
     operations are exact and the passes can reorder them
   - the functions that return a real use the other builtins, but they never compare nor truncate the
     result, so a rounding difference stays small

   The operations of int16 saturate, so they cannot be reordered, but the passes do it. This is another known
   bug, and the values are kept small to avoid it.

   Every statement that opens a block or that makes a loop advance is in a single line. In this way the
   lines of a failing program can be removed one by one, and what remains is not valid or it still ends. *)

type type_ = Int | Real | Bool | Int16 | Array | Record | Matrix

(* The counters of the loops cannot be changed *)
type access = ReadOnly | Changeable

type variable = {name: string; t: type_; access: access}

(* The functions called by the others, with the types of their arguments *)
type callee = {fn: string; params: type_ list}

(* - [next] makes the names unique, so it also advances with the variables that are out of scope
   - [seen] has expressions that were already used. Some are repeated, to test the ones computed once. *)
type scope = {variables: variable list; callees: callee list; next: int; seen: (type_ * string) list}

type program =
  { code: string
  ; exact: string list  (** functions of two integers that return an integer *)
  ; approximate: string list  (** functions of two reals that return a real *) }

let isScalar = function Int | Real | Bool | Int16 -> true | Array | Record | Matrix -> false

let pick rng l = List.nth l (Random.State.int rng (List.length l))

let chance rng p = Random.State.float rng 1.0 < p

let between rng low high = low + Random.State.int rng (high - low + 1)

let sprintf = Printf.sprintf

let typeName = function
  | Int ->
      "int"
  | Real ->
      "real"
  | Bool ->
      "bool"
  | Int16 ->
      "int16"
  | Array ->
      "array(int, 4)"
  | Record ->
      "rec"
  | Matrix ->
      "array(array(int, 2), 3)"

let allows (needed : access) (access : access) : bool =
  match (needed, access) with ReadOnly, _ | Changeable, Changeable -> true | Changeable, ReadOnly -> false

let findVariable ?(access = ReadOnly) rng scope t =
  match List.filter (fun v -> v.t = t && allows access v.access) scope.variables with
  | [] ->
      None
  | variables ->
      Some (pick rng variables).name

(* {1 Expressions} *)

let literal rng t =
  match t with
  | Int ->
      if chance rng 0.05 then pick rng ["2147483647"; "1073741824"; "65536"; "46341"]
      else string_of_int (between rng (-9) 20)
  | Real ->
      sprintf "%.2f" (float_of_int (between rng (-16) 16) /. 4.0)
  | Bool ->
      pick rng ["true"; "false"]
  | Int16 ->
      if chance rng 0.2 then sprintf "int16(%s)" (pick rng ["32767"; "-32768"; "20000"; "-20000"])
      else sprintf "int16(%d)" (between rng (-300) 300)
  | Array | Record | Matrix ->
      invalid_arg "literal"

(* The values that are stored are limited, so they do not grow in the loops nor lose exact digits *)
let limited t e =
  match t with
  | Int ->
      sprintf "%s %% 1000" e
  | Real ->
      sprintf "floor(clip(%s, -512.0, 512.0) * 16.0) / 16.0" e
  | Int16 ->
      sprintf "%s %% int16(301)" e
  | Bool | Array | Record | Matrix ->
      e

let rec exp rng scope t depth =
  match List.filter (fun (seen, _) -> seen = t) scope.seen with
  | _ :: _ as seen when depth > 0 && chance rng 0.12 ->
      snd (pick rng seen)
  | _ ->
      newExp rng scope t depth

and newExp rng scope t depth =
  let variable = if chance rng 0.75 then findVariable rng scope t else None in
  if depth <= 0 || chance rng 0.18 then match variable with Some name -> name | None -> literal rng t
  else
    let sub t = exp rng scope t (depth - 1) in
    let same () = sub t in
    let op operators = sprintf "(%s %s %s)" (same ()) (pick rng operators) (same ()) in
    let choose () = sprintf "(if %s then %s else %s)" (sub Bool) (same ()) (same ()) in
    let limits () = sprintf "%s(%s, %s)" (pick rng ["min"; "max"]) (same ()) (same ()) in
    let withVariable t f = match findVariable rng scope t with Some name -> [(fun () -> f name)] | None -> [] in
    let common = [choose; limits; (fun () -> sprintf "abs(%s)" (same ())); (fun () -> sprintf "(-%s)" (same ()))] in
    let options =
      match t with
      | Int ->
          common
          @ [ (fun () -> op ["+"; "-"; "*"])
            ; (fun () -> op ["+"; "-"])
            ; (fun () -> op ["&"; "|"; "^"])
            ; (fun () ->
                sprintf "(%s %s %s %s %s)" (same ()) (pick rng ["+"; "-"]) (same ()) (pick rng ["+"; "-"]) (same ()) )
            ; (fun () -> sprintf "(%s * %s)" (same ()) (pick rng ["8"; "2"; "0"; "1"; "-1"; "-4"]))
            ; (fun () ->
                sprintf "(%s %s %s)" (same ()) (pick rng ["/"; "%"]) (pick rng ["3"; "7"; "-4"; "8"; "2"; "1"; "64"]) )
            ; (fun () ->
                let positive = sprintf "((%s & 3) + 1)" (same ()) in
                sprintf "(%d %s (9 / %s))" (between rng 10 40) (pick rng ["/"; "%"]) positive )
            ; (fun () -> sprintf "((%s + 1) %% %s)" (same ()) (pick rng ["64"; "20"; "4"]))
            ; (fun () -> sprintf "(%s << (%s & 3))" (same ()) (same ()))
            ; (fun () -> sprintf "(%s >> %s)" (same ()) (pick rng ["1"; "2"; "31"]))
            ; (fun () -> sprintf "clip(%s, -5, 90)" (same ()))
            ; (fun () -> sprintf "int(%s)" (sub (pick rng [Real; Bool; Int16])))
            ; (fun () -> sprintf "int(floor(%s))" (sub Real))
            ; (fun () -> callTwice rng scope depth)
            ; (fun () -> call rng scope depth)
            ; (fun () -> call rng scope depth) ]
          @ withVariable Array (fun a -> sprintf "%s[abs(%s %% 4)]" a (same ()))
          @ withVariable Array (fun a -> sprintf "size(%s)" a)
          @ withVariable Record (fun r -> sprintf "%s.%s" r (pick rng ["a"; "p.x"; "v[1]"]))
          @ withVariable Matrix (fun m -> sprintf "%s[abs(%s %% 3)][%d]" m (same ()) (between rng 0 1))
      | Real ->
          common
          @ [ (fun () -> op ["+"; "-"])
            ; (fun () -> op ["+"; "-"])
            ; (fun () -> sprintf "(%s * %s)" (same ()) (pick rng ["0.5"; "2.0"; "-1.0"; "1.0"; "0.0"]))
            ; (fun () -> sprintf "(%s / %s)" (same ()) (pick rng ["2.0"; "4.0"; "0.5"; "1.0"]))
            ; (fun () -> sprintf "%s(%s)" (pick rng ["floor"; "ceil"]) (same ()))
            ; (fun () -> sprintf "clip(%s, -2.0, 6.0)" (same ()))
            ; (fun () -> sprintf "real(%s %% 100)" (sub Int))
            ; (fun () -> sprintf "real(%s)" (sub (pick rng [Bool; Int16]))) ]
          @ withVariable Record (fun r -> sprintf "%s.%s" r (pick rng ["b"; "p.y"]))
      | Bool ->
          let compared t = sprintf "(%s %s %s)" (sub t) (pick rng ["<"; ">"; "<="; ">="; "=="; "<>"]) (sub t) in
          [ choose
          ; (fun () -> compared Int)
          ; (fun () -> compared Real)
          ; (fun () -> compared Int16)
          ; (fun () -> op ["&&"; "||"])
          ; (fun () -> sprintf "not(%s)" (same ()))
          ; (fun () -> sprintf "bool(%s)" (sub (pick rng [Int; Real]))) ]
      | Int16 ->
          common
          @ [ (fun () -> op ["+"; "-"; "*"])
            ; (fun () ->
                sprintf "(%s %s %s %s %s)" (same ()) (pick rng ["+"; "-"]) (same ()) (pick rng ["+"; "-"]) (same ()) )
            ; (fun () -> sprintf "int16(%s)" (sub Int))
            ; (fun () -> sprintf "(%s * int16(%s))" (same ()) (pick rng ["3"; "-2"; "1"; "0"; "-1"]))
            ; (fun () -> sprintf "(%s %s int16(%s))" (same ()) (pick rng ["/"; "%"]) (pick rng ["3"; "-7"; "8"]))
            ; (fun () -> sprintf "int16(%s %% 300)" (sub Int))
            ; (fun () -> sprintf "int16(clip(%s, -300.0, 300.0))" (sub Real))
            ; (fun () -> sprintf "int16(%s)" (sub Bool)) ]
      | Array | Record | Matrix ->
          invalid_arg "exp"
    in
    (pick rng options) ()

(* When both calls share the memory, the result depends on their order and on none of them being removed *)
and callTwice rng scope depth =
  let called = call rng scope depth in
  sprintf "(%s * %s - %s)" called (pick rng ["3"; "0"]) called

and call ?(alone = false) rng scope depth =
  let argument t =
    match t with
    | Array | Record | Matrix ->
        findVariable ~access:Changeable rng scope t
    | Int | Real | Bool | Int16 ->
        Some (limited t (exp rng scope t (depth - 2)))
  in
  let others = List.filter (fun {params; _} -> not (List.for_all isScalar params)) scope.callees in
  match if alone && others <> [] then others else scope.callees with
  | [] ->
      literal rng Int
  | callees ->
      let {fn; params} = pick rng callees in
      let args = List.filter_map argument params in
      (* The calls with the same instance share the memory, which makes their order visible *)
      let called = sprintf "%s(%s)" fn (String.concat ", " args) in
      if List.compare_lengths args params <> 0 then literal rng Int
      else if chance rng 0.6 then sprintf "(s_%s:%s)" fn called
      else called

let stored rng scope t depth = limited t (exp rng scope t depth)

(* The long expressions are not repeated, since the programs would grow too much *)
let remember scope t e =
  let e = match t with Int16 -> "(" ^ limited t e ^ ")" | _ -> e in
  if String.length e > 100 then scope else {scope with seen= (t, e) :: scope.seen}

(* {1 Statements} *)

let scalars = [Int; Int; Int; Real; Bool; Int16]

(* Combines all the variables in an integer, so an error in any of them changes the result *)
let digest scope =
  let value {name; t; _} =
    let real e = sprintf "int(%s * 16.0)" e in
    match t with
    | Int ->
        name
    | Real ->
        real name
    | Bool | Int16 ->
        sprintf "int(%s)" name
    | Array ->
        sprintf "%s[0] + %s[1] * 3 + %s[2] * 5 + %s[3] * 7" name name name name
    | Record ->
        sprintf "%s.a + %s * 3 + %s.v[0] * 5 + %s.v[1] * 7 + %s.p.x * 11" name (real (name ^ ".b")) name name name
    | Matrix ->
        sprintf "%s[0][0] + %s[0][1] * 3 + %s[1][0] * 5 + %s[2][1] * 7" name name name name
  in
  let add total variable = sprintf "(%s * 3 + %s) %% 65521" total (value variable) in
  List.fold_left add "0" scope.variables

let fresh rng ?(access = Changeable) scope t =
  let name = sprintf "%s%d" (pick rng ["v"; "i"; "x"; "clip_"; "row"; "value"]) scope.next in
  let declared = {scope with next= scope.next + 1; variables= {name; t; access} :: scope.variables} in
  (name, declared)

let declaration rng scope t =
  let value = match t with Int | Real | Bool | Int16 -> exp rng scope t 3 | Array | Record | Matrix -> "" in
  let name, declared = fresh rng (remember scope t value) t in
  let int depth = stored rng scope Int depth in
  let line =
    match t with
    | Int | Real | Bool | Int16 ->
        sprintf "val %s : %s = %s;" name (typeName t) (limited t value)
    | Array when chance rng 0.7 ->
        sprintf "val %s = [%s, %s, %s, %s];" name (int 1) (int 1) (int 1) (int 1)
    | Record when chance rng 0.7 ->
        sprintf "val %s = rec {a = %s, b = %s, v = [1, 2, %s], p = pt {x = %s, y = 1.5}};" name (int 1)
          (stored rng scope Real 1) (int 0) (int 1)
    | Array | Record | Matrix ->
        sprintf "val %s : %s;" name (typeName t)
  in
  (declared, [line])

(* The value of a whole array, record or matrix. The literals read what they can be assigned to. *)
let rec aggregate rng scope t depth =
  let int () = stored rng scope Int 1 in
  let literal () =
    match t with
    | Array ->
        sprintf "[%s, %s, %s, %s]" (int ()) (int ()) (int ()) (int ())
    | Record ->
        sprintf "rec {a = %s, b = %s, v = [%s, 2, %s], p = pt {x = %s, y = 1.5}}" (int ()) (stored rng scope Real 1)
          (int ()) (int ()) (int ())
    | Matrix ->
        sprintf "[[%s, %s], [%s, 4], [5, %s]]" (int ()) (int ()) (int ()) (int ())
    | Int | Real | Bool | Int16 ->
        invalid_arg "aggregate"
  in
  let k = Random.State.float rng 1.0 in
  if depth > 0 && k < 0.25 then
    let then_ = aggregate rng scope t (depth - 1) in
    sprintf "(if %s then %s else %s)" (exp rng scope Bool 2) then_ (aggregate rng scope t (depth - 1))
  else if k < 0.7 then Option.value ~default:(literal ()) (findVariable rng scope t)
  else literal ()

let assignment rng scope =
  let assignWhole t place = sprintf "%s = %s;" place (aggregate rng scope t 1) in
  let assign t place = sprintf "%s = %s;" place (stored rng scope t 3) in
  match pick rng (scalars @ [Array; Array; Record; Record; Matrix]) with
  | (Int | Real | Bool | Int16) as t ->
      Option.map (assign t) (findVariable ~access:Changeable rng scope t)
  | Array ->
      let to_element a = assign Int (sprintf "%s[%d]" a (between rng 0 3)) in
      if chance rng 0.3 then Option.map (assignWhole Array) (findVariable ~access:Changeable rng scope Array)
      else Option.map to_element (findVariable ~access:Changeable rng scope Array)
  | (Record | Matrix) as t when chance rng 0.3 ->
      Option.map (assignWhole t) (findVariable ~access:Changeable rng scope t)
  | Record ->
      let t, member = pick rng [(Int, "a"); (Int, "p.x"); (Real, "b"); (Int, "v[1]")] in
      Option.map (fun r -> assign t (r ^ "." ^ member)) (findVariable ~access:Changeable rng scope Record)
  | Matrix ->
      let place m = sprintf "%s[%d][%d]" m (between rng 0 2) (between rng 0 1) in
      Option.map (fun m -> assign Int (place m)) (findVariable ~access:Changeable rng scope Matrix)

(* Reads the same elements before and after the call, which can change them *)
let callAlone rng scope =
  let declare scope value =
    let name, scope = fresh rng scope Int in
    (scope, [sprintf "val %s : int = %s;" name value])
  in
  let result = call ~alone:true rng scope 3 in
  match findVariable rng scope Array with
  | Some a ->
      let elements = sprintf "max(%s[0], %s[1])" a a in
      let scope, before = declare scope elements in
      let scope, called = declare scope result in
      let scope, after = declare scope elements in
      (scope, before @ called @ after)
  | None ->
      declare scope result

let indent = List.map (fun line -> "   " ^ line)

let rec block rng scope depth ~returns =
  let rec loop scope n =
    if n = 0 then (scope, [])
    else
      let scope, lines = statement rng scope depth ~returns in
      let scope, rest = loop scope (n - 1) in
      (scope, lines @ rest)
  in
  loop scope (between rng 1 4)

(* A block whose variables are not visible after it *)
and closed rng scope depth ~returns =
  let inner, lines = block rng scope depth ~returns in
  ({scope with next= inner.next}, indent lines)

and statement rng scope depth ~returns =
  let k = Random.State.float rng 1.0 in
  if k < 0.1 then callAlone rng scope
  else if k < 0.12 then
    let called = call rng scope 3 in
    let name, scope = fresh rng scope Int in
    (scope, [sprintf "_ = %s;" called; sprintf "val %s : int = %s;" name (limited Int called)])
  else if k < 0.15 then
    let increment name = sprintf "%s = (%s + 1) %% %s;" name name (pick rng ["64"; "20"; "100"]) in
    (scope, Option.to_list (Option.map increment (findVariable ~access:Changeable rng scope Int)))
  else if k < 0.4 then declaration rng scope (pick rng (scalars @ [Array; Record; Matrix]))
  else if k < 0.75 || depth = 0 then
    if returns && chance rng 0.05 then (scope, [sprintf "return %s;" (stored rng scope Int 2)])
    else (scope, Option.to_list (assignment rng scope))
  else if k < 0.88 then
    let cond = exp rng scope Bool 2 in
    let scope, then_ = closed rng scope (depth - 1) ~returns in
    if chance rng 0.5 then
      let scope, else_ = closed rng scope (depth - 1) ~returns in
      (scope, (sprintf "if (%s) {" cond :: then_) @ ("} else {" :: else_) @ ["}"])
    else (scope, (sprintf "if (%s) {" cond :: then_) @ ["}"])
  else if k < 0.95 then
    let counter, inner = fresh rng ~access:ReadOnly scope Int in
    let inner, body = closed rng inner (depth - 1) ~returns:false in
    let scope = {scope with next= inner.next} in
    let times = between rng 1 4 in
    if chance rng 0.5 then (scope, (sprintf "iter (%s, %d) {" counter times :: body) @ ["}"])
    else
      ( scope
      , (sprintf "val %s = 0;" counter :: sprintf "while (%s < %d) { %s = %s + 1;" counter times counter counter :: body)
        @ ["}"] )
  else
    let value = exp rng scope Int 1 in
    let scope, first = closed rng scope 0 ~returns in
    let scope, second = closed rng scope 0 ~returns in
    let scope, last = closed rng scope 0 ~returns in
    ( scope
    , (sprintf "match (%s %% 3) {" value :: "0 -> {" :: first)
      @ ("}" :: "1 -> {" :: second) @ ("}" :: "_ -> {" :: last) @ ["}"; "}"] )

(* {1 Functions} *)

let memory rng scope =
  let declare (scope, lines) t =
    let name, scope = fresh rng scope t in
    (scope, lines @ [sprintf "   mem %s : %s;" name (typeName t)])
  in
  let types = List.filter (fun _ -> chance rng 0.2) [Int; Int; Real; Int16; Bool; Array; Record; Matrix] in
  List.fold_left declare (scope, []) types

(* The odd functions have two integer arguments, so they can be called from the outside *)
let exactFunction rng callees i =
  let any = [Int; Real; Bool; Int16; Array; Record; Matrix] in
  let params = if i mod 2 = 1 then [Int; Int] else List.init (between rng 1 3) (fun _ -> pick rng any) in
  let variables = List.mapi (fun i t -> {name= sprintf "a%d_" i; t; access= Changeable}) params in
  let scope, mem = memory rng {variables; callees; next= 0; seen= []} in
  let scope, body = block rng scope 2 ~returns:true in
  let fn = sprintf "f%d" i in
  let args = List.map (fun v -> sprintf "%s : %s" v.name (typeName v.t)) variables in
  let header = sprintf "fun %s(%s) : int {" fn (String.concat ", " args) in
  (* Without the digest there is more code that is not used, which some passes remove *)
  let observed = if chance rng 0.8 then " + " ^ digest scope else "" in
  let return = sprintf "   return (%s%s) %% 65521;" (exp rng scope Int 3) observed in
  ({fn; params}, (header :: mem) @ indent body @ [return; "}"])

(* Calls the function many times with the same memory *)
let repeated fn =
  [ sprintf "fun run_%s(a : int, b : int) : int {" fn
  ; "   val total = 0;"
  ; sprintf "   iter (i, 4) { total = (total * 31 + %s(a + i, b)) %% 65521; }" fn
  ; "   return total;"
  ; "}" ]

let rec smoothExp rng variables depth =
  if depth = 0 || chance rng 0.15 then
    if chance rng 0.7 then pick rng variables else pick rng ["0.1"; "0.7"; "1.0"; "2.0"; "-0.3"; "3.5"; "pi()"; "0.0"]
  else
    let sub () = smoothExp rng variables (depth - 1) in
    let binary () = sprintf "(%s %s %s)" (sub ()) (pick rng ["+"; "-"; "*"]) (sub ()) in
    let divided () = sprintf "(%s / (1.0 + abs(%s)))" (sub ()) (sub ()) in
    let by_constant () = sprintf "(%s %s %s)" (sub ()) (pick rng ["*"; "/"]) (pick rng ["3.0"; "0.7"; "-2.0"; "1.0"]) in
    let unary () =
      sprintf "%s(clip(%s, -3.0, 3.0))" (pick rng ["sin"; "cos"; "tanh"; "exp"; "atan"; "cosh"]) (sub ())
    in
    let positive () = sprintf "%s(1.0 + abs(%s))" (pick rng ["sqrt"; "log"; "log10"]) (sub ()) in
    let power () =
      sprintf "pow(0.5 + abs(%s), %s)" (sub ()) (pick rng ["2.0"; "3.0"; "4.0"; "0.5"; "-1.0"; "1.0"; "0.0"; "1.7"])
    in
    let square () = sprintf "pow(%s, 2.0)" (sub ()) in
    let limited () = sprintf "%s(%s, %s)" (pick rng ["min"; "max"]) (sub ()) (sub ()) in
    let negated () = sprintf "(-%s)" (sub ()) in
    (pick rng [binary; binary; binary; divided; by_constant; unary; positive; power; square; limited; negated]) ()

let approximateFunction rng i =
  let value variables = sprintf "clip(%s, -10.0, 10.0)" (smoothExp rng variables 4) in
  let variables = ["x"; "y"; "state"] in
  ( sprintf "g%d" i
  , [ sprintf "fun g%d(x : real, y : real) : real {" i
    ; "   mem state : real;"
    ; sprintf "   val u = %s;" (value variables)
    ; sprintf "   state = %s;" (value ("u" :: variables))
    ; sprintf "   return %s + u * 0.5 + state * 0.25;" (value ("u" :: variables))
    ; "}" ] )

let declarations =
  [ "type pt { val x : int; val y : real; }"
  ; "type rec { val a : int; val b : real; val v : array(int, 3); val p : pt; }" ]

let generate (seed : int) : program =
  let rng = Random.State.make [|seed|] in
  let add (callees, code) i =
    let callee, lines = exactFunction rng callees i in
    (callee :: callees, code @ lines)
  in
  let indices = List.init 8 Fun.id in
  let _, functions = List.fold_left add ([], []) indices in
  let called = List.filter_map (fun i -> if i mod 2 = 1 then Some (sprintf "f%d" i) else None) indices in
  let approximate = List.init 4 (approximateFunction rng) in
  let code = declarations @ functions @ List.concat_map repeated called @ List.concat_map snd approximate in
  { code= String.concat "\n" code ^ "\n"
  ; exact= List.map (fun fn -> "run_" ^ fn) called
  ; approximate= List.map fst approximate }
