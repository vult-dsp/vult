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

(* The integers of Vult have 32 bits and wrap around. The numbers of JavaScript and Lua are doubles, and
   the integers of Python have no limit, so their results are converted to 32 bits.

   The range of every expression is estimated to convert only the results that can be out of range. The
   intermediate results of an expression are not converted while they are exact. *)
open Core.Prog
open Util.Maps

type range = {low: float; high: float}

let full = {low= -2147483648.0; high= 2147483647.0}

let int16_range = {low= -32768.0; high= 32767.0}

let point n = {low= n; high= n}

let hull a b = {low= Float.min a.low b.low; high= Float.max a.high b.high}

let fits (inside : range) (r : range) = r.low >= inside.low && r.high <= inside.high

let magnitude r = Float.max (Float.abs r.low) (Float.abs r.high)

let add a b = {low= a.low +. b.low; high= a.high +. b.high}

let negate r = {low= -.r.high; high= -.r.low}

let multiply a b =
  let products = [a.low *. b.low; a.low *. b.high; a.high *. b.low; a.high *. b.high] in
  {low= CCList.fold_left Float.min Float.infinity products; high= CCList.fold_left Float.max Float.neg_infinity products}

type language =
  { exact: float  (** the integers up to this one are represented exactly *)
  ; shift_wraps: bool  (** the left shift gives 32 bits *) }

let javascript = {exact= 9007199254740992.0; shift_wraps= true}

(* The function "bit.tobit" of LuaJIT is correct only up to 2^51 *)
let lua = {exact= 2251799813685248.0; shift_wraps= true}

(* The integers of Python are always exact, but the small ones are faster *)
let python = {exact= Float.pow 2.0 100.0; shift_wraps= false}

let wrap_name = "int_wrap"

let multiply_name = "int_mul"

(* The value of an expression as a 32-bit integer *)
let rec value (lang : language) (e : exp) : exp = fst (convert lang e)

(* The value of an expression and its range *)
and convert (lang : language) (e : exp) : exp * range =
  let ((e, range) as result) = compute lang e in
  if e.t.t <> TInt || fits full range then result else (C.ecall ~loc:e.loc wrap_name [e] C.int_t, full)

(* The expression without the last conversion, and its range *)
and compute (lang : language) (e : exp) : exp * range =
  let convert = convert lang in
  let compute = compute lang in
  let limited ((e : exp), range) =
    if fits full range then (e, range) else (C.ecall ~loc:e.loc wrap_name [e] C.int_t, full)
  in
  match (e.e, e.t.t) with
  | EInt n, _ ->
      (e, point (float_of_int n))
  | EUnOp (UOpNeg, e1), TInt ->
      let e1, range = compute e1 in
      ({e with e= EUnOp (UOpNeg, e1)}, negate range)
  | EOp (((OpAdd | OpSub) as op), e1, e2), TInt ->
      let combine range1 range2 = add range1 (if op = OpSub then negate range2 else range2) in
      let ((c1, range1) as r1) = compute e1 in
      let ((c2, range2) as r2) = compute e2 in
      let range = combine range1 range2 in
      if magnitude range <= lang.exact then ({e with e= EOp (op, c1, c2)}, range)
      else
        let e1, range1 = limited r1 in
        let e2, range2 = limited r2 in
        ({e with e= EOp (op, e1, e2)}, combine range1 range2)
  | EOp (OpMul, e1, e2), TInt ->
      let ((c1, range1) as r1) = compute e1 in
      let ((c2, range2) as r2) = compute e2 in
      let range = multiply range1 range2 in
      if magnitude range <= lang.exact then ({e with e= EOp (OpMul, c1, c2)}, range)
      else
        let e1, range1 = limited r1 in
        let e2, range2 = limited r2 in
        let range = multiply range1 range2 in
        if magnitude range <= lang.exact then ({e with e= EOp (OpMul, e1, e2)}, range)
        else (C.ecall ~loc:e.loc multiply_name [e1; e2] C.int_t, full)
  (* The mask only keeps bits that are the same before the conversion *)
  | EOp (OpBand, ({e= EInt mask; _} as e1), e2), TInt when mask >= 0 ->
      ({e with e= EOp (OpBand, e1, fst (compute e2))}, {low= 0.0; high= float_of_int mask})
  | EOp (OpBand, e1, ({e= EInt mask; _} as e2)), TInt when mask >= 0 ->
      ({e with e= EOp (OpBand, fst (compute e1), e2)}, {low= 0.0; high= float_of_int mask})
  | EOp (OpLsh, e1, e2), TInt when not lang.shift_wraps ->
      let e1, range = convert e1 in
      let e2 = fst (convert e2) in
      let factor =
        match e2.e with
        | EInt n when n >= 0 && n < 32 ->
            point (Float.pow 2.0 (float_of_int n))
        | _ ->
            {low= 1.0; high= Float.pow 2.0 31.0}
      in
      let range = multiply range factor in
      ({e with e= EOp (OpLsh, e1, e2)}, range)
  | EOp (OpRsh, e1, e2), TInt ->
      let e1, range = convert e1 in
      ({e with e= EOp (OpRsh, e1, fst (convert e2))}, hull range {low= -1.0; high= 0.0})
  | EOp (OpDiv, e1, ({e= EInt n; _} as e2)), TInt when n <> -1 ->
      let e1, range = convert e1 in
      let range = hull range (negate range) in
      ({e with e= EOp (OpDiv, e1, e2)}, {range with high= Float.min range.high full.high})
  | EOp (OpDiv, e1, e2), TInt ->
      ({e with e= EOp (OpDiv, fst (convert e1), fst (convert e2))}, hull full (negate full))
  | EOp (OpMod, e1, ({e= EInt n; _} as e2)), TInt when n <> 0 ->
      let last = Float.abs (float_of_int n) -. 1.0 in
      let e1, range = convert e1 in
      ({e with e= EOp (OpMod, e1, e2)}, {low= (if range.low >= 0.0 then 0.0 else -.last); high= last})
  | EIf {cond; then_; else_}, TInt ->
      let then_, range1 = convert then_ in
      let else_, range2 = convert else_ in
      ({e with e= EIf {cond= fst (convert cond); then_; else_}}, hull range1 range2)
  | ECall {path= "abs"; args= [e1]}, TInt ->
      let e1, range = convert e1 in
      ({e with e= ECall {path= "abs"; args= [e1]}}, {low= 0.0; high= magnitude range})
  | ECall {path= "clip"; args= [e1; ({e= EInt low; _} as e2); ({e= EInt high; _} as e3)]}, TInt when low <= high ->
      ( {e with e= ECall {path= "clip"; args= [fst (convert e1); e2; e3]}}
      , {low= float_of_int low; high= float_of_int high} )
  | _, TInt16 ->
      (nested lang e, int16_range)
  | ( ( EUnit
      | EEmptyValue
      | EBool _
      | EReal _
      | EFixed _
      | EString _
      | EId _
      | EUnOp _
      | EOp _
      | EIndex _
      | EArray _
      | ECall _
      | EIf _
      | ETuple _
      | EMember _
      | ETMember _
      | ERecord _ )
    , (TVoid _ | TInt | TReal | TString | TBool | TFix16 | TArray _ | TList _ | TStruct _ | TTuple _ | TEmptyType) ) ->
      (nested lang e, full)

and nested (lang : language) (e : exp) : exp =
  let value = value lang in
  match e.e with
  | EUnit | EEmptyValue | EBool _ | EInt _ | EReal _ | EFixed _ | EString _ | EId _ ->
      e
  | EUnOp (op, e1) ->
      {e with e= EUnOp (op, value e1)}
  | EOp (op, e1, e2) ->
      {e with e= EOp (op, value e1, value e2)}
  | EIndex {e= e1; index} ->
      {e with e= EIndex {e= value e1; index= value index}}
  | EArray elems ->
      {e with e= EArray (CCList.map value elems)}
  | ETuple elems ->
      {e with e= ETuple (CCList.map value elems)}
  | ECall {path; args} ->
      {e with e= ECall {path; args= CCList.map value args}}
  | EIf {cond; then_; else_} ->
      {e with e= EIf {cond= value cond; then_= value then_; else_= value else_}}
  | EMember (e1, m) ->
      {e with e= EMember (value e1, m)}
  | ETMember (e1, i) ->
      {e with e= ETMember (value e1, i)}
  | ERecord {path; elems} ->
      {e with e= ERecord {path; elems= CCList.map (fun (n, e) -> (n, value e)) elems}}

let rec lexp (lang : language) (l : lexp) : lexp =
  match l.l with
  | LWild | LId _ ->
      l
  | LMember (e, m) ->
      {l with l= LMember (lexp lang e, m)}
  | LIndex {e; index} ->
      {l with l= LIndex {e= lexp lang e; index= value lang index}}
  | LTuple elems ->
      {l with l= LTuple (CCList.map (lexp lang) elems)}

let isIncrement (name : string) (e : exp) : bool =
  match e.e with
  | EOp (OpAdd, {e= EInt 1; _}, {e= EId id; _}) | EOp (OpAdd, {e= EId id; _}, {e= EInt 1; _}) ->
      String.equal id name
  | _ ->
      false

(* The variable of a loop 'while (i < n)' that is only incremented by one, so it cannot be out of range *)
let counterOf (cond : exp) (body : stmt) : string option =
  let assigned name =
    Core.Analysis.fold_stmt
      (fun acc (s : stmt) ->
        match s.s with StmtBind ({l= LId id; _}, e) when String.equal id name -> e :: acc | _ -> acc )
      [] body
  in
  match cond.e with
  | EOp (OpLt, {e= EId name; t= {t= TInt; _}; _}, _) -> (
    match assigned name with [e] when isIncrement name e -> Some name | _ -> None )
  | _ ->
      None

let rec stmt (lang : language) (counters : Set.t) (s : stmt) : stmt =
  let value = value lang in
  match s.s with
  | StmtDecl (d, init) ->
      {s with s= StmtDecl (d, Option.map value init)}
  | StmtBind ({l= LId name; _}, e) when isIncrement name e && Set.mem name counters ->
      s
  | StmtBind (l, e) ->
      {s with s= StmtBind (lexp lang l, value e)}
  | StmtReturn e ->
      {s with s= StmtReturn (value e)}
  | StmtBlock stmts ->
      {s with s= StmtBlock (CCList.map (stmt lang counters) stmts)}
  | StmtIf (cond, then_, else_) ->
      {s with s= StmtIf (value cond, stmt lang counters then_, Option.map (stmt lang counters) else_)}
  | StmtWhile (cond, body) ->
      (* The counter of an outer loop can be incremented many times here *)
      let counters = match counterOf cond body with Some name -> Set.singleton name | None -> Set.empty in
      {s with s= StmtWhile (value cond, stmt lang counters body)}
  | StmtSwitch (e, cases, default) ->
      let cases = CCList.map (fun (e, body) -> (e, stmt lang counters body)) cases in
      {s with s= StmtSwitch (value e, cases, Option.map (stmt lang counters) default)}

let top_stmt (lang : language) (t : top_stmt) : top_stmt =
  match t.top with
  | TopFunction (def, body) ->
      {t with top= TopFunction (def, stmt lang Set.empty body)}
  | TopExternal _ | TopType _ | TopAlias _ | TopConstant _ ->
      t

let run (code : Util.Args.code) (stmts : top_stmt list) : top_stmt list =
  match code with
  | JSCode ->
      CCList.map (top_stmt javascript) stmts
  | LuaCode ->
      CCList.map (top_stmt lua) stmts
  | PythonCode ->
      CCList.map (top_stmt python) stmts
  | NoCode | CppCode | JavaCode | JuliaCode | ZigCode ->
      stmts
