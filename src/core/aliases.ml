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

(* The arrays and records are passed by reference, so two arguments of a function can be the same variable, or one can be
   a part of the other. Only the types tell when that is not possible. *)
open Prog
open Util.Maps
module Place = Effects.Place

type t =
  { types: member list Map.t
  ; inside: Set.t Lazy.t Map.t  (** the arrays and records that are part of each type of record *)
  ; exposed: Set.t Lazy.t  (** the functions that can receive a part of their own memory in an argument *)
  ; arguments: type_ Map.t  (** the arrays and records that the function receives *) }

let rec typeKey (t : type_) : string =
  match t.t with
  | TStruct {path; _} ->
      path
  | TArray (size, t) ->
      Printf.sprintf "%s[%i]" (typeKey t) size
  | TList t ->
      typeKey t ^ "[]"
  | TVoid _ | TInt | TInt16 | TReal | TString | TBool | TFix16 | TTuple _ | TEmptyType ->
      Pla.print (Print.print_type_ t)

let rec addInside (types : member list Map.t) (found : Set.t) (t : type_) : Set.t =
  let key = typeKey t in
  if Set.mem key found then found
  else
    match t.t with
    | TStruct {path; members} ->
        Map.get_or ~default:members path types
        |> CCList.fold_left (fun found (_, t, _, _) -> addInside types found t) (Set.add key found)
    | TArray (_, t) | TList t ->
        addInside types (Set.add key found) t
    | TTuple elems ->
        CCList.fold_left (addInside types) (Set.add key found) elems
    | TVoid _ | TInt | TInt16 | TReal | TString | TBool | TFix16 | TEmptyType ->
        found

let rec isInside (aliases : t) ~(outer : type_) (inner : string) : bool =
  String.equal (typeKey outer) inner
  ||
  match outer.t with
  | TStruct {path; _} ->
      Option.fold ~none:true ~some:(fun inside -> Set.mem inner (Lazy.force inside)) (Map.find_opt path aliases.inside)
  | TArray (_, t) | TList t ->
      isInside aliases ~outer:t inner
  | TTuple elems ->
      CCList.exists (fun outer -> isInside aliases ~outer inner) elems
  | TVoid _ | TInt | TInt16 | TReal | TString | TBool | TFix16 | TEmptyType ->
      false

let context_name = "_ctx"

(* A call to a function that has memory, and the variables that it receives *)
type call = {caller: string; callee: string; context: Place.t list; args: Place.t list}

(* The variables that an argument can refer to. The other values are new. *)
let rec placesOf (e : exp) : Place.t list =
  match e.e with EIf {then_; else_; _} -> placesOf then_ @ placesOf else_ | _ -> Option.to_list (Place.of_exp e)

let hasMemory (def : function_def) : bool =
  match def.args with {name; _} :: _ -> String.equal name context_name | [] -> false

let callsWithMemory (prog : prog) : call list =
  let functions =
    CCList.filter_map
      (fun (top : top_stmt) ->
        match top.top with
        | TopFunction (def, body) ->
            Some (def, body)
        | TopExternal _ | TopType _ | TopAlias _ | TopConstant _ ->
            None )
      prog
  in
  let with_memory =
    CCList.filter (fun (def, _) -> hasMemory def) functions
    |> CCList.map (fun ((def : function_def), _) -> def.name)
    |> Set.of_list
  in
  let addCall caller calls (e : exp) =
    match e.e with
    | ECall {path; args= context :: args} when Set.mem path with_memory ->
        let args = CCList.filter (fun (arg : exp) -> Effects.isAggregate arg.t) args in
        {caller; callee= path; context= placesOf context; args= CCList.flat_map placesOf args} :: calls
    | _ ->
        calls
  in
  CCList.fold_left
    (fun calls ((def : function_def), body) -> Effects.foldExpressions (addCall def.name) calls body)
    [] functions

(* An argument of the caller can be a part of its memory only when the caller is one of these functions too *)
let rec exposedFunctions (calls : call list) (exposed : Set.t) : Set.t =
  let passesMemory call =
    (Set.mem call.caller exposed && not (CCList.is_empty call.args))
    || CCList.exists (fun arg -> CCList.exists (Place.overlaps arg) call.context) call.args
  in
  let found, rest = CCList.partition passesMemory calls in
  if CCList.is_empty found then exposed
  else exposedFunctions rest (CCList.fold_left (fun exposed call -> Set.add call.callee exposed) exposed found)

let ofProgram (prog : prog) : t =
  let types =
    CCList.fold_left
      (fun types (top : top_stmt) ->
        match top.top with
        | TopType {path; members} ->
            Map.add path members types
        | TopFunction _ | TopExternal _ | TopAlias _ | TopConstant _ ->
            types )
      Map.empty prog
  in
  let inside members = CCList.fold_left (fun found (_, t, _, _) -> addInside types found t) Set.empty members in
  { types
  ; inside= Map.map (fun members -> lazy (inside members)) types
  ; exposed= lazy (exposedFunctions (callsWithMemory prog) Set.empty)
  ; arguments= Map.empty }

let inFunction (aliases : t) (def : function_def) : t =
  let canBeAliased (param : param) =
    Effects.isAggregate param.t
    && ((not (String.equal param.name context_name)) || Set.mem def.name (Lazy.force aliases.exposed))
  in
  let add arguments (param : param) = if canBeAliased param then Map.add param.name param.t arguments else arguments in
  {aliases with arguments= CCList.fold_left add Map.empty def.args}

(* The type of a part of a value, when it is known *)
let partType (aliases : t) (t : type_) (step : Place.step) : type_ option =
  match (step, t.t) with
  | Member name, TStruct {path; members} ->
      Map.get_or ~default:members path aliases.types
      |> CCList.find_map (fun (member, t, _, _) -> if String.equal member name then Some t else None)
  | Element, (TArray (_, t) | TList t) ->
      Some t
  | Item i, TTuple elems ->
      CCList.nth_opt elems i
  | (Member _ | Element | Item _), _ ->
      None

(* The smallest array or record that has all the place. [is_whole] tells that it is the place. *)
type container = {t: type_; is_whole: bool}

let rec containerOf (aliases : t) (t : type_) (steps : Place.step list) : container =
  match steps with
  | [] ->
      {t; is_whole= true}
  | step :: rest -> (
    match partType aliases t step with
    | Some part when Effects.isAggregate part ->
        containerOf aliases part rest
    | Some _ | None ->
        {t; is_whole= false} )

let canContain (aliases : t) (a : container) (b : container) : bool =
  a.is_whole && isInside aliases ~outer:a.t (typeKey b.t)

let areArgumentsAliased (aliases : t) (a : Place.t) (b : Place.t) : bool =
  match (Map.find_opt a.root aliases.arguments, Map.find_opt b.root aliases.arguments) with
  | Some a_type, Some b_type when not (String.equal a.root b.root) ->
      let a = containerOf aliases a_type a.steps and b = containerOf aliases b_type b.steps in
      canContain aliases a b || canContain aliases b a
  | (Some _ | None), (Some _ | None) ->
      false

let isPartOfAnother (aliases : t) (place : Place.t) : bool =
  Map.exists
    (fun root _ -> (not (String.equal root place.root)) && areArgumentsAliased aliases place {root; steps= []})
    aliases.arguments

let canOverlap (aliases : t) (a : Place.t) (b : Place.t) : bool = Place.overlaps a b || areArgumentsAliased aliases a b
