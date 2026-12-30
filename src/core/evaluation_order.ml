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

open Prog

let rec isSimpleValue (e : exp) : bool =
  match e.e with
  | EUnit | EBool _ | EInt _ | EReal _ | EFixed _ | EString _ ->
      true
  | EId _ | EMember _ ->
      true
  | EUnOp (_, e) ->
      isSimpleValue e
  | _ ->
      false

let isSimpleIf (e : exp) : bool =
  match e.e with
  | EIf {cond; then_; else_} ->
      isSimpleValue cond && isSimpleValue then_ && isSimpleValue else_
  | _ ->
      false

(* The children are visited in the order in which they are evaluated *)
let foldMapChildren (f : 'a -> exp -> 'a * exp) (acc : 'a) (e : exp) : 'a * exp =
  match e.e with
  | EUnit | EEmptyValue | EBool _ | EInt _ | EReal _ | EFixed _ | EString _ | EId _ ->
      (acc, e)
  | EUnOp (op, e1) ->
      let acc, e1 = f acc e1 in
      (acc, {e with e= EUnOp (op, e1)})
  | EOp (op, e1, e2) ->
      let acc, e1 = f acc e1 in
      let acc, e2 = f acc e2 in
      (acc, {e with e= EOp (op, e1, e2)})
  | EIndex {e= e1; index} ->
      let acc, e1 = f acc e1 in
      let acc, index = f acc index in
      (acc, {e with e= EIndex {e= e1; index}})
  | EArray elems ->
      let acc, elems = CCList.fold_left_map f acc elems in
      (acc, {e with e= EArray elems})
  | ECall {path; args} ->
      let acc, args = CCList.fold_left_map f acc args in
      (acc, {e with e= ECall {path; args}})
  | EIf {cond; then_; else_} ->
      let acc, cond = f acc cond in
      let acc, then_ = f acc then_ in
      let acc, else_ = f acc else_ in
      (acc, {e with e= EIf {cond; then_; else_}})
  | ETuple elems ->
      let acc, elems = CCList.fold_left_map f acc elems in
      (acc, {e with e= ETuple elems})
  | EMember (e1, name) ->
      let acc, e1 = f acc e1 in
      (acc, {e with e= EMember (e1, name)})
  | ETMember (e1, n) ->
      let acc, e1 = f acc e1 in
      (acc, {e with e= ETMember (e1, n)})
  | ERecord {path; elems} ->
      let acc, elems =
        CCList.fold_left_map
          (fun acc (name, e) ->
            let acc, e = f acc e in
            (acc, (name, e)) )
          acc elems
      in
      (acc, {e with e= ERecord {path; elems}})

module Map = Util.Maps.Map
module Set = Util.Maps.Set

(* A place of the memory. [container] is the type of the smallest array or record that has all of it, which is its own
   type when it is one of them. *)
type region = {place: Effects.Place.t; container: type_; is_whole: bool  (** the container is the place *)}

(* Joining the places takes constant time, since it is done for every expression *)
type places = NoPlace | Place of region | Join of places * places

let join (a : places) (b : places) : places =
  match (a, b) with NoPlace, places | places, NoPlace -> places | _ -> Join (a, b)

let rec existsPlace (f : region -> bool) (places : places) : bool =
  match places with NoPlace -> false | Place place -> f place | Join (a, b) -> existsPlace f a || existsPlace f b

(* What is known about the functions, and about the one that is being changed *)
type program =
  { pure: Effects.pure_functions
  ; signatures: Effects.signatures
  ; inside: Set.t Lazy.t Map.t  (** the arrays and records that are part of each type of record *)
  ; arguments: Set.t  (** the arrays and records that the function receives *) }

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

let rec isInside (program : program) ~(outer : type_) (inner : string) : bool =
  String.equal (typeKey outer) inner
  ||
  match outer.t with
  | TStruct {path; _} ->
      Option.fold ~none:true ~some:(fun inside -> Set.mem inner (Lazy.force inside)) (Map.find_opt path program.inside)
  | TArray (_, t) | TList t ->
      isInside program ~outer:t inner
  | TTuple elems ->
      CCList.exists (fun outer -> isInside program ~outer inner) elems
  | TVoid _ | TInt | TInt16 | TReal | TString | TBool | TFix16 | TEmptyType ->
      false

(* Two arguments can be the same variable, or one can be a part of the other *)
let canBeSame (program : program) (a : region) (b : region) : bool =
  let has (a : region) (b : region) = a.is_whole && isInside program ~outer:a.container (typeKey b.container) in
  (not (String.equal a.place.root b.place.root))
  && Set.mem a.place.root program.arguments && Set.mem b.place.root program.arguments
  && (has a b || has b a)

let overlap (program : program) (a : places) (b : places) : bool =
  let overlaps a b = Effects.Place.overlaps a.place b.place || canBeSame program a b in
  match (a, b) with NoPlace, _ | _, NoPlace -> false | _ -> existsPlace (fun a -> existsPlace (overlaps a) b) a

let rec containerOf (e : exp) : type_ =
  if Effects.isAggregate e.t then e.t
  else match e.e with EMember (e, _) | EIndex {e; _} | ETMember (e, _) -> containerOf e | _ -> e.t

let placeOf (e : exp) : places =
  match Effects.Place.of_exp e with
  | Some place ->
      Place {place; container= containerOf e; is_whole= Effects.isAggregate e.t}
  | None ->
      NoPlace

let placesOf (elems : exp list) : places = CCList.fold_left (fun places e -> join places (placeOf e)) NoPlace elems

type summary =
  { hoists: bool  (** a part of it is computed before the statement *)
  ; pure: bool
  ; changes: bool  (** it can change the memory, which the functions only receive as an aggregate *)
  ; isolated: bool  (** it does not read the memory. A reference to an aggregate does not read it. *)
  ; safe: bool  (** it can be evaluated when its value is not needed: it always ends and cannot fail *)
  ; reorders: bool  (** the passes would change the order of evaluation *)
  ; reads: places
  ; writes: places }

let nothing : summary =
  { hoists= false
  ; pure= true
  ; changes= false
  ; isolated= true
  ; safe= true
  ; reorders= false
  ; reads= NoPlace
  ; writes= NoPlace }

let rec isLiteral (e : exp) : bool =
  match e.e with
  | EBool _ | EInt _ | EReal _ | EFixed _ | EString _ ->
      true
  | EUnOp (_, e) ->
      isLiteral e
  | EArray elems ->
      CCList.for_all isLiteral elems
  | ERecord {elems; _} ->
      CCList.for_all (fun (_, e) -> isLiteral e) elems
  | _ ->
      false

(* Whether the passes compute the expression before the statement *)
let isHoisted (e : exp) : bool =
  match (e.e, e.t.t) with
  | EIf _, _ ->
      not (isSimpleIf e)
  | (EArray _ | ERecord _), _ ->
      not (isLiteral e)
  | ECall _, TTuple _ ->
      true
  | _ ->
      false

(* The arguments that select an aggregate are copied before the call *)
let rec selectsAggregate (e : exp) : bool =
  Effects.isAggregate e.t
  && match e.e with EIf _ -> true | EMember (e, _) | EIndex {e; _} -> selectsAggregate e | _ -> false

(* Whether the value is a part of the result of a call, which is not in a variable *)
let rec isPartOfResult (e : exp) : bool =
  match e.e with
  | ECall _ ->
      Option.is_none (Effects.Place.of_exp e)
  | EMember (e, _) | EIndex {e; _} | ETMember (e, _) ->
      isPartOfResult e
  | _ ->
      false

(* The arguments that the call changes and that need a variable of their own *)
let storedArguments (program : program) (e : exp) : bool list =
  match e.e with
  | ECall {path; args} ->
      CCList.map2
        (fun (arg : exp) changes -> changes && Effects.isAggregate arg.t && isPartOfResult arg)
        args
        (Effects.changesArgument program.signatures path (CCList.length args))
  | _ ->
      []

(* Whether the passes always compute the expression before the statement. They replace an if-expression by one of its
   branches when the condition is constant, which is not known yet. *)
let isAlwaysHoisted (e : exp) : bool = match e.e with EIf _ -> false | _ -> isHoisted e

(* Whether an expression has to be computed before the ones that follow it *)
let isOvertaken (e : exp) (first : summary) (later : summary) : bool =
  later.hoists
  && (not (isAlwaysHoisted e))
  && ((not (first.pure || later.pure)) || (first.changes && not later.isolated) || (later.changes && not first.isolated))

(* Whether the operands of the expression can be evaluated in any order: the passes sort the ones of the sums and
   products, and C++ does not define the order of the others *)
let hasUnorderedOperands (parent : exp) : bool =
  match parent.e with EOp ((OpLand | OpLor), _, _) | EIf _ -> false | _ -> true

(* Whether one of the operands changes what the other one uses, so the first one has to be computed before *)
let isDisturbed (program : program) (parent : exp) (e : exp) (first : summary) (later : summary) : bool =
  hasUnorderedOperands parent
  && (not (isAlwaysHoisted e))
  && ( overlap program first.writes later.reads
     || overlap program first.reads later.writes
     || overlap program first.writes later.writes )

let sequence (first : summary) (later : summary) : summary =
  { hoists= first.hoists || later.hoists
  ; pure= first.pure && later.pure
  ; changes= first.changes || later.changes
  ; isolated= first.isolated && later.isolated
  ; safe= first.safe && later.safe
  ; reorders= first.reorders || later.reorders
  ; reads= join first.reads later.reads
  ; writes= join first.writes later.writes }

(* The right side of a logical operator is not evaluated when the left side decides the result *)
let needsBranch (right : summary) : bool = right.hoists && not right.safe

(* Whether the operation always ends and cannot fail, without looking at its operands *)
let isSafe (e : exp) : bool =
  match e.e with
  | EIndex {index; _} ->
      isLiteral index
  | EOp ((OpDiv | OpMod), _, divisor) ->
      isLiteral divisor
  | ECall {path; _} ->
      Builtin.is_pure_name path
  | _ ->
      true

(* An expression that was examined, so it is visited once. The summary of a child depends on its parent too. *)
type node = {exp: exp; summary: summary; children: child list}

and child = {node: node; summary: summary; stored: bool  (** its parent needs it in a variable *)}

let summarize (program : program) (e : exp) (children : child list) : summary =
  let add (child : child) later =
    let all = sequence child.summary later in
    let is_disturbed = isDisturbed program e child.node.exp child.summary later in
    { all with
      hoists= all.hoists || is_disturbed
    ; reorders= all.reorders || is_disturbed || isOvertaken child.node.exp child.summary later }
  in
  let all = CCList.fold_right add children nothing in
  let all = {all with hoists= all.hoists || isHoisted e; safe= all.safe && isSafe e} in
  match (e.e, children) with
  | EOp ((OpLand | OpLor), _, _), [_; right] ->
      {all with reorders= all.reorders || needsBranch right.summary}
  | ECall {path; args}, _ ->
      let is_pure = Effects.isPureCall program.pure path in
      let changes = (not is_pure) && CCList.exists (fun (arg : exp) -> Effects.isAggregate arg.t) args in
      let aggregates = CCList.filter (fun (arg : exp) -> Effects.isAggregate arg.t) args in
      let changed =
        CCList.combine args (Effects.changesArgument program.signatures path (CCList.length args))
        |> CCList.filter_map (fun ((arg : exp), is_changed) ->
            if is_changed && Effects.isAggregate arg.t then Some arg else None )
      in
      { all with
        pure= all.pure && is_pure
      ; changes= all.changes || changes
      ; reads= join all.reads (placesOf aggregates)
      ; writes= join all.writes (placesOf changed) }
  (* The aggregates are copied *)
  | (EIf _ | EArray _ | ETuple _ | ERecord _), _ ->
      let copied = CCList.map (fun (child : child) -> child.node.exp) children in
      let copied = CCList.filter (fun (e : exp) -> Effects.isAggregate e.t) copied in
      {all with isolated= all.isolated && CCList.is_empty copied; reads= join all.reads (placesOf copied)}
  | (EMember _ | EIndex _ | ETMember _), _ ->
      if Effects.isAggregate e.t then all else {all with isolated= false; reads= join all.reads (placeOf e)}
  | _ ->
      all

let rec examine (program : program) (e : exp) : node =
  let copiesArguments = match e.e with ECall {path; _} -> not (Builtin.is_pure_name path) | _ -> false in
  let child (children, stored) (child : exp) =
    let node = examine program child in
    let is_stored, stored = match stored with is_stored :: rest -> (is_stored, rest) | [] -> (false, []) in
    let copied = copiesArguments && selectsAggregate child in
    let summary =
      { node.summary with
        hoists= node.summary.hoists || copied || is_stored
      ; reorders= node.summary.reorders || is_stored }
    in
    (({node; summary; stored= is_stored} :: children, stored), child)
  in
  let (children, _), _ = foldMapChildren child ([], storedArguments program e) e in
  let children = CCList.rev children in
  {exp= e; summary= summarize program e children; children}

(* [next] is the number of the next temporary variable of the function, and [before] has the statements to run
   before the current one, the last one first *)
type state = {next: int; before: stmt list}

let push (state : state) (s : stmt) : state = {state with before= s :: state.before}

let toBlock (loc : Util.Loc.t) (state : state) : stmt =
  match state.before with [s] -> s | stmts -> {s= StmtBlock (CCList.rev stmts); loc}

let declareTemp (state : state) (t : type_) (loc : Util.Loc.t) : state * lexp * exp =
  let name = "_eval_temp_" ^ string_of_int state.next in
  let state = push state {s= StmtDecl ({d= DId (name, None); t; loc}, None); loc} in
  ({state with next= state.next + 1}, {l= LId name; t; loc}, {e= EId name; t; loc})

let store (state : state) (e : exp) : state * exp =
  let state, l, temp = declareTemp state e.t e.loc in
  (push state {s= StmtBind (l, e); loc= e.loc}, temp)

(* Computes the value now. The aggregates that are in a variable stay there, since the function that
   receives them can change them, and only their indices are computed. *)
let rec settle (state : state) (e : exp) : state * exp =
  match e.e with
  | _ when not (Effects.isAggregate e.t && Option.is_some (Effects.Place.of_exp e)) ->
      store state e
  | EMember (e1, name) ->
      let state, e1 = settle state e1 in
      (state, {e with e= EMember (e1, name)})
  | ETMember (e1, i) ->
      let state, e1 = settle state e1 in
      (state, {e with e= ETMember (e1, i)})
  | EIndex {e= e1; index} ->
      let state, e1 = settle state e1 in
      let state, index = if isLiteral index then (state, index) else store state index in
      (state, {e with e= EIndex {e= e1; index}})
  | _ ->
      (state, e)

(* The value of an expression whose parts are evaluated in different branches *)
type branches = {cond: node; if_true: branch; if_false: branch}

and branch = Decided of bool | Evaluated of node

let branches (node : node) : branches option =
  match (node.exp.e, node.children) with
  | _ when not node.summary.reorders ->
      None
  | EOp (OpLand, _, _), [cond; right] when needsBranch right.summary ->
      Some {cond= cond.node; if_true= Evaluated right.node; if_false= Decided false}
  | EOp (OpLor, _, _), [cond; right] when needsBranch right.summary ->
      Some {cond= cond.node; if_true= Decided true; if_false= Evaluated right.node}
  | EIf _, [cond; then_; else_] ->
      Some {cond= cond.node; if_true= Evaluated then_.node; if_false= Evaluated else_.node}
  | _ ->
      None

(* Adds the statements to run before using the resulting expression *)
let rec exp (program : program) (state : state) (node : node) : state * exp =
  match branches node with
  | _ when not node.summary.reorders ->
      (state, node.exp)
  | Some _ ->
      let state, l, temp = declareTemp state node.exp.t node.exp.loc in
      (assign program (fun e -> StmtBind (l, e)) state node, temp)
  | None ->
      (* Each child with what is evaluated after it *)
      let _, children =
        CCList.fold_right
          (fun (child : child) (later, children) -> (sequence child.summary later, (child, later) :: children))
          node.children (nothing, [])
      in
      let parent = node.exp in
      let visit (state, children) (child : exp) =
        match children with
        | [] ->
            ((state, []), child)
        | ({node; summary; stored}, later) :: rest ->
            let state, value = exp program state node in
            (* The value of an if-expression with branches is already in a variable *)
            let is_stored = Option.is_some (branches node) in
            let state, value =
              if is_stored then (state, value)
              else if stored || isOvertaken child summary later || isDisturbed program parent child summary later then
                settle state value
              else (state, value)
            in
            ((state, rest), value)
      in
      let (state, _), e = foldMapChildren visit (state, children) node.exp in
      (state, e)

(* Adds the statement that uses the value, or one in each branch *)
and assign (program : program) (use : exp -> stmt_d) (state : state) (node : node) : state =
  let loc = node.exp.loc in
  match branches node with
  | None ->
      let state, e = exp program state node in
      push state {s= use e; loc}
  | Some {cond; if_true; if_false} ->
      let branch state branch =
        let inner = {state with before= []} in
        let inner =
          match branch with
          | Decided value ->
              push inner {s= use {node.exp with e= EBool value}; loc}
          | Evaluated node ->
              assign program use inner node
        in
        ({state with next= inner.next}, toBlock loc inner)
      in
      let state, cond = exp program state cond in
      let state, then_ = branch state if_true in
      let state, else_ = branch state if_false in
      push state {s= StmtIf (cond, then_, Some else_); loc}

let rec lexp (program : program) (state : state) (l : lexp) : state * lexp =
  match l.l with
  | LWild | LId _ ->
      (state, l)
  | LMember (l1, name) ->
      let state, l1 = lexp program state l1 in
      (state, {l with l= LMember (l1, name)})
  | LIndex {e; index} ->
      let state, e = lexp program state e in
      let state, index = exp program state (examine program index) in
      (state, {l with l= LIndex {e; index}})
  | LTuple elems ->
      let state, elems = CCList.fold_left_map (lexp program) state elems in
      (state, {l with l= LTuple elems})

let rec stmt (program : program) (state : state) (s : stmt) : state =
  let add state sd = push state {s with s= sd} in
  let value state e = exp program state (examine program e) in
  match s.s with
  | StmtDecl (_, None) ->
      push state s
  | StmtDecl (d, Some e) ->
      let state, e = value state e in
      add state (StmtDecl (d, Some e))
  | StmtBind (l, e) ->
      let state, l = lexp program state l in
      let node = examine program e in
      if node.summary.reorders then assign program (fun e -> StmtBind (l, e)) state node else add state (StmtBind (l, e))
  | StmtReturn e ->
      let node = examine program e in
      if node.summary.reorders then assign program (fun e -> StmtReturn e) state node else push state s
  | StmtBlock stmts ->
      let inner = CCList.fold_left (stmt program) {state with before= []} stmts in
      add {state with next= inner.next} (StmtBlock (CCList.rev inner.before))
  | StmtIf (cond, then_, else_) ->
      let state, cond = value state cond in
      let state, then_ = nested program state then_ in
      let state, else_ = nestedOption program state else_ in
      add state (StmtIf (cond, then_, else_))
  | StmtWhile (cond, body) ->
      let node = examine program cond in
      if node.summary.hoists then
        (* The condition is computed again at the end of each iteration *)
        let state, l, temp = declareTemp state cond.t cond.loc in
        let update state = assign program (fun e -> StmtBind (l, e)) state node in
        let state = update state in
        let inner = update (stmt program {state with before= []} body) in
        let body = {s= StmtBlock (CCList.rev inner.before); loc= s.loc} in
        add {state with next= inner.next} (StmtWhile (temp, body))
      else
        let state, body = nested program state body in
        add state (StmtWhile (cond, body))
  | StmtSwitch (cond, cases, default) ->
      let state, cond = value state cond in
      let case state (value, body) =
        let state, body = nested program state body in
        (state, (value, body))
      in
      let state, cases = CCList.fold_left_map case state cases in
      let state, default = nestedOption program state default in
      add state (StmtSwitch (cond, cases, default))

and nested (program : program) (state : state) (s : stmt) : state * stmt =
  let inner = stmt program {state with before= []} s in
  ({state with next= inner.next}, toBlock s.loc inner)

and nestedOption (program : program) (state : state) (s : stmt option) : state * stmt option =
  match s with
  | None ->
      (state, None)
  | Some s ->
      let state, s = nested program state s in
      (state, Some s)

let insideTypes (prog : prog) : Set.t Lazy.t Map.t =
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
  Map.map (fun members -> lazy (inside members)) types

let run (prog : prog) : prog =
  let program =
    { pure= Effects.pureFunctions prog
    ; signatures= Effects.signatures prog
    ; inside= insideTypes prog
    ; arguments= Set.empty }
  in
  CCList.map
    (fun (top : top_stmt) ->
      match top.top with
      | TopFunction (def, body) ->
          let references = CCList.filter (fun (param : param) -> Effects.isAggregate param.t) def.args in
          let arguments = Set.of_list (CCList.map (fun (param : param) -> param.name) references) in
          let _, body = nested {program with arguments} {next= 0; before= []} body in
          {top with top= TopFunction (def, body)}
      | TopExternal _ | TopType _ | TopAlias _ | TopConstant _ ->
          top )
    prog
