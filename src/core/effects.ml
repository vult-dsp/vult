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
   which calls can be removed, repeated or reordered.

   - A pure function only depends on its arguments and changes nothing. [pureFunctions] finds them.
   - The other functions can change the records and arrays they receive: [signatures] tells which of
     their arguments.

   Both follow the calls between the functions: a function is not pure if it calls one that is not, and it
   changes an argument if it gives it to a function that changes it. *)

open Prog
open Analysis
open Util.Maps

(* The function that duplicates a value, inserted by [Copies] *)
let copy_name = "copy"

(* {1 Purity} *)

(* The names of the functions of the program that are pure *)
type pure_functions = Set.t

(* What is known without looking at the program: only the builtin functions can be pure *)
let unknown_program : pure_functions = Set.empty

let pure_builtin = Builtin.is_pure_name

let scalar_type (t : type_) = match t.t with TInt | TInt16 | TReal | TString | TBool | TFix16 -> true | _ -> false

let rec calls_exp calls (e : exp) =
  match e.e with
  | ECall {path; args} ->
      CCList.fold_left calls_exp (Set.add path calls) args
  | EUnOp (_, e) | EMember (e, _) | ETMember (e, _) ->
      calls_exp calls e
  | EOp (_, lhs, rhs) | EIndex {e= lhs; index= rhs} ->
      calls_exp (calls_exp calls lhs) rhs
  | EArray elems | ETuple elems ->
      CCList.fold_left calls_exp calls elems
  | EIf {cond; then_; else_} ->
      calls_exp (calls_exp (calls_exp calls cond) then_) else_
  | ERecord {elems; _} ->
      CCList.fold_left (fun calls (_, e) -> calls_exp calls e) calls elems
  | EUnit | EEmptyValue | EBool _ | EInt _ | EReal _ | EFixed _ | EString _ | EId _ ->
      calls

let calls_lexp calls (l : lexp) =
  let rec loop calls (l : lexp) =
    match l.l with
    | LIndex {e; index} ->
        calls_exp (loop calls e) index
    | LMember (e, _) ->
        loop calls e
    | LTuple elems ->
        CCList.fold_left loop calls elems
    | LWild | LId _ ->
        calls
  in
  loop calls l

let calls_stmt calls s =
  fold_stmt
    (fun calls (s : stmt) ->
      match s.s with
      | StmtDecl (_, init) ->
          Option.fold ~none:calls ~some:(calls_exp calls) init
      | StmtBind (lhs, rhs) ->
          calls_exp (calls_lexp calls lhs) rhs
      | StmtReturn e ->
          calls_exp calls e
      | StmtIf (cond, _, _) | StmtWhile (cond, _) ->
          calls_exp calls cond
      | StmtSwitch (cond, cases, _) ->
          CCList.fold_left (fun calls (case, _) -> calls_exp calls case) (calls_exp calls cond) cases
      | StmtBlock _ ->
          calls )
    calls s

let rec writes_nonlocal_lexp (l : lexp) =
  match l.l with
  | LMember _ | LIndex _ ->
      true
  | LTuple elems ->
      CCList.exists writes_nonlocal_lexp elems
  | LWild | LId _ ->
      false

let rec writes_nonlocal_stmt (s : stmt) =
  match s.s with
  | StmtBind (lhs, _) ->
      writes_nonlocal_lexp lhs
  | StmtBlock stmts ->
      CCList.exists writes_nonlocal_stmt stmts
  | StmtIf (_, then_, else_) ->
      writes_nonlocal_stmt then_ || Option.fold ~none:false ~some:writes_nonlocal_stmt else_
  | StmtWhile (_, body) ->
      writes_nonlocal_stmt body
  | StmtSwitch (_, cases, default) ->
      CCList.exists (fun (_, body) -> writes_nonlocal_stmt body) cases
      || Option.fold ~none:false ~some:writes_nonlocal_stmt default
  | StmtDecl _ | StmtReturn _ ->
      false

(** The pure functions of the program. They only use scalar values. *)
let pureFunctions (prog : prog) : pure_functions =
  let definitions =
    CCList.filter_map
      (fun (top : top_stmt) ->
        match top.top with
        | TopFunction (def, body)
          when CCList.for_all (fun (param : param) -> scalar_type param.t) def.args
               && scalar_type (snd def.t)
               && not (writes_nonlocal_stmt body) ->
            Some (def.name, body)
        | _ ->
            None )
      prog
  in
  let calls = CCList.map (fun (name, body) -> (name, calls_stmt Set.empty body)) definitions in
  let names = Set.of_list (CCList.map fst definitions) in
  let callers =
    let add caller callee callers =
      Map.add callee (caller :: Option.value ~default:[] (Map.find_opt callee callers)) callers
    in
    CCList.fold_left (fun callers (caller, calls) -> Set.fold (add caller) calls callers) Map.empty calls
  in
  let hasUnknownCall (_, calls) = Set.exists (fun call -> not (pure_builtin call || Set.mem call names)) calls in
  let rec addCallers impure pending =
    match pending with
    | [] ->
        impure
    | name :: pending when Set.mem name impure ->
        addCallers impure pending
    | name :: pending ->
        addCallers (Set.add name impure) (Option.value ~default:[] (Map.find_opt name callers) @ pending)
  in
  let impure = addCallers Set.empty (CCList.map fst (CCList.filter hasUnknownCall calls)) in
  Set.diff names impure

let joinPure : pure_functions -> pure_functions -> pure_functions = Set.union

let isPureCall (pure_functions : pure_functions) (path : string) : bool =
  pure_builtin path || Set.mem path pure_functions

(** Whether evaluating the expression has no effects, and gives the same value each time *)
let rec isPure (pure_functions : pure_functions) (e : exp) : bool =
  match e.e with
  | ECall {path; args} ->
      isPureCall pure_functions path && CCList.for_all (isPure pure_functions) args
  | EUnOp (_, e) | EMember (e, _) | ETMember (e, _) ->
      isPure pure_functions e
  | EOp (_, lhs, rhs) | EIndex {e= lhs; index= rhs} ->
      isPure pure_functions lhs && isPure pure_functions rhs
  | EArray elems | ETuple elems ->
      CCList.for_all (isPure pure_functions) elems
  | EIf {cond; then_; else_} ->
      isPure pure_functions cond && isPure pure_functions then_ && isPure pure_functions else_
  | ERecord {elems; _} ->
      CCList.for_all (fun (_, e) -> isPure pure_functions e) elems
  | EUnit | EEmptyValue | EBool _ | EInt _ | EReal _ | EFixed _ | EString _ | EId _ ->
      true

(** Whether all the functions that the statement calls are pure *)
let callsOnlyPure (pure_functions : pure_functions) (s : stmt) : bool =
  Set.for_all (isPureCall pure_functions) (calls_stmt Set.empty s)

(* {1 Changed arguments} *)

let isAggregate (t : type_) : bool =
  match t.t with
  | TArray _ | TList _ | TStruct _ | TTuple _ ->
      true
  | TVoid _ | TInt | TInt16 | TReal | TString | TBool | TFix16 | TEmptyType ->
      false

(* The storage where a value is. All the elements of an array are taken as the same place. *)
module Place = struct
  type step = Member of string | Element | Item of int

  type t = {root: string; steps: step list}

  let add (step : step) (place : t) : t = {place with steps= place.steps @ [step]}

  let rec of_exp (e : exp) : t option =
    match e.e with
    | EId root ->
        Some {root; steps= []}
    | EMember (e, name) ->
        Option.map (add (Member name)) (of_exp e)
    | EIndex {e; _} ->
        Option.map (add Element) (of_exp e)
    | ETMember (e, i) ->
        Option.map (add (Item i)) (of_exp e)
    | ECall {path= "list_get"; args= e :: _} ->
        Option.map (add Element) (of_exp e)
    | EUnit
    | EEmptyValue
    | EBool _
    | EInt _
    | EReal _
    | EFixed _
    | EString _
    | EUnOp _
    | EOp _
    | EArray _
    | ECall _
    | EIf _
    | ETuple _
    | ERecord _ ->
        None

  let rec of_lexp (l : lexp) : t list =
    match l.l with
    | LWild ->
        []
    | LId root ->
        [{root; steps= []}]
    | LMember (l, name) ->
        CCList.map (add (Member name)) (of_lexp l)
    | LIndex {e; _} ->
        CCList.map (add Element) (of_lexp e)
    | LTuple elems ->
        CCList.flat_map of_lexp elems

  let rec overlapping (a : step list) (b : step list) : bool =
    match (a, b) with [], _ | _, [] -> true | a :: a_rest, b :: b_rest -> a = b && overlapping a_rest b_rest

  let overlaps (a : t) (b : t) : bool = String.equal a.root b.root && overlapping a.steps b.steps
end

(* The arguments that each function changes *)
type signatures = bool list Map.t

let changesArgument (signatures : signatures) (path : string) (count : int) : bool list =
  match Map.find_opt path signatures with
  | Some changed when CCList.length changed = count ->
      changed
  | _ -> (
    match Builtin.of_name path with
    (* The builtins that change something are the ones of the lists, which receive the list first *)
    | Some _ ->
        CCList.init count (fun i -> i = 0 && not (Builtin.is_discardable_name path))
    | None ->
        CCList.init count (fun _ -> not (String.equal path copy_name)) )

(* Applies [f] to the expressions of a statement and of the ones nested in it *)
let foldExpressions (f : 'a -> exp -> 'a) (acc : 'a) (s : stmt) : 'a =
  let exp = Mapper.make (fun () state e -> (Mapper.setData state (f (Mapper.getData state) e), e)) in
  let state, _ = Mapper.stmt {Mapper.identity with exp} () (Mapper.defaultState acc) s in
  Mapper.getData state

let changedPlaces (signatures : signatures) (s : stmt) : Place.t list =
  let assigned =
    Analysis.fold_stmt (fun acc (s : stmt) -> match s.s with StmtBind (l, _) -> Place.of_lexp l @ acc | _ -> acc) [] s
  in
  foldExpressions
    (fun acc (e : exp) ->
      match e.e with
      | ECall {path; args} ->
          CCList.combine args (changesArgument signatures path (CCList.length args))
          |> CCList.fold_left
               (fun acc ((arg : exp), changes) ->
                 match Place.of_exp arg with Some place when changes && isAggregate arg.t -> place :: acc | _ -> acc )
               acc
      | _ ->
          acc )
    assigned s

(** The variables that the statement changes *)
let changedNames (signatures : signatures) (s : stmt) : Set.t =
  CCList.fold_left (fun names (p : Place.t) -> Set.add p.root names) Set.empty (changedPlaces signatures s)

(* A function can call others that are found to change their arguments later, so it is repeated until
   nothing changes. *)
let rec getSignatures (known : signatures) (prog : prog) : signatures =
  let updated =
    CCList.fold_left
      (fun acc (t : top_stmt) ->
        match t.top with
        | TopFunction (def, body) ->
            let names = changedNames acc body in
            Map.add def.name (CCList.map (fun (p : param) -> Set.mem p.name names) def.args) acc
        | TopExternal (def, _) ->
            Map.add def.name (CCList.map (fun (p : param) -> not p.const) def.args) acc
        | TopType _ | TopAlias _ | TopConstant _ ->
            acc )
      known prog
  in
  if Map.equal (CCList.equal Bool.equal) known updated then known else getSignatures updated prog

(* The first pass assumes that the functions do not change their arguments, otherwise the recursive
   ones would never be found to leave them unchanged. *)
let initialSignatures (prog : prog) : signatures =
  CCList.fold_left
    (fun acc (t : top_stmt) ->
      match t.top with
      | TopFunction (def, _) ->
          Map.add def.name (CCList.map (fun _ -> false) def.args) acc
      | TopExternal _ | TopType _ | TopAlias _ | TopConstant _ ->
          acc )
    Map.empty prog

(** The arguments that each function of the program changes *)
let signatures (prog : prog) : signatures = getSignatures (initialSignatures prog) prog
