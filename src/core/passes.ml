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
open Util.Maps
open Analysis

type data =
  { repeat: bool
  ; ticks: int Map.t (* The number of the next temporary variable of each function *)
  ; function_deps: Set.t Map.t
  ; type_deps: Set.t Map.t
  ; constants: exp Map.t }

type env =
  { in_if_exp: bool
  ; in_function: bool
  ; bound_if: bool
  ; bound_call: bool
  ; bound_array: bool
  ; bound_record: bool
  ; current_function: function_def option
  ; parent_op: operator option (* The operator that uses the current expression as operand *)
  ; args: Util.Args.args }

let default_data () : data =
  {repeat= false; ticks= Map.empty; function_deps= Map.empty; type_deps= Map.empty; constants= Map.empty}

let default_env args : env =
  { args
  ; in_if_exp= false
  ; in_function= false
  ; bound_if= false
  ; current_function= None
  ; bound_call= false
  ; bound_array= false
  ; bound_record= false
  ; parent_op= None }

let reapply (state : data Mapper.state) =
  let data = Mapper.getData state in
  Mapper.setData state {data with repeat= true}

let currentFunction env =
  match env.current_function with
  | None ->
      failwith "not in a function"
  | Some {name; args= {name= ctx; t; _} :: _; _} ->
      (name, ctx, t)
  | Some _ ->
      failwith "function has no context"

let isValue (e : exp) = match e.e with EReal _ | EInt _ | EBool _ | EFixed _ -> true | _ -> false

module ConstantPropagation = struct
  let isLiteral (e : exp) : bool =
    match e.e with EReal _ | EInt _ | EBool _ | EFixed _ | EString _ -> true | _ -> false

  let top_stmt =
    Mapper.makeExpander
    @@ fun _env state (top : top_stmt) ->
    match top with
    | {top= TopConstant (name, _, _, e, _); _} when isLiteral e ->
        let data = Mapper.getData state in
        let constants = Map.add name e data.constants in
        let state = Mapper.setData state {data with constants} in
        (state, [top])
    | _ ->
        (state, [top])

  let exp =
    Mapper.make
    @@ fun env state (e : exp) ->
    match e with
    | {e= EId name; t; loc} when env.in_function -> (
        let data = Mapper.getData state in
        match Map.find_opt name data.constants with
        | Some lit ->
            (reapply state, {e= lit.e; t; loc})
        | None ->
            (state, e) )
    | _ ->
        (state, e)

  let mapper = {Mapper.identity with exp; top_stmt}
end

(* The number of the next temporary variable of the current function *)
let getTick (env : env) (state : data Mapper.state) : data Mapper.state * int =
  let name = match env.current_function with None -> "" | Some def -> def.name in
  let data = Mapper.getData state in
  let n = Option.value ~default:0 (Map.find_opt name data.ticks) in
  (Mapper.setData state {data with ticks= Map.add name (n + 1) data.ticks}, n)

module CollectDependencies = struct
  let initializeDeps map name =
    let set = match Map.find_opt name map with None -> Set.empty | Some set -> set in
    Map.add name set map

  let addFunctionDep (state : data Mapper.state) name dep =
    let data = Mapper.getData state in
    let set = match Map.find_opt name data.function_deps with None -> Set.empty | Some set -> set in
    let set = Set.add dep set in
    let function_deps = Map.add name set data.function_deps in
    let data = {data with function_deps} in
    Mapper.setData state data

  (* The records that a type contains. The members of a record that was already found are skipped. *)
  let rec recordsOfType (acc : Set.t) (t : type_) : Set.t =
    match t.t with
    | TStruct {path; _} when Set.mem path acc ->
        acc
    | TStruct {path; members} ->
        recordsOfMembers (Set.add path acc) members
    | TArray (_, elem) | TList elem ->
        recordsOfType acc elem
    | TTuple elems | TVoid (Some elems) ->
        CCList.fold_left recordsOfType acc elems
    | TVoid None | TInt | TInt16 | TReal | TString | TBool | TFix16 | TEmptyType ->
        acc

  and recordsOfMembers (acc : Set.t) (members : member list) : Set.t =
    CCList.fold_left (fun acc (_, t, _, _) -> recordsOfType acc t) acc members

  let exp =
    Mapper.make
    @@ fun env state (e : exp) ->
    match e with
    | {e= ECall {path; _}; _} -> (
      match env.current_function with
      | None ->
          (state, e)
      | Some def ->
          let state = addFunctionDep state def.name path in
          (state, e) )
    | _ ->
        (state, e)

  let top_stmt =
    Mapper.makeExpander
    @@ fun _env state (top : top_stmt) ->
    let data = Mapper.getData state in
    match top with
    | {top= TopType {path; members}; _} ->
        let type_deps = Map.add path (recordsOfMembers Set.empty members) data.type_deps in
        let data = {data with type_deps} in
        (Mapper.setData state data, [top])
    | {top= TopFunction ({name; _}, _); _} ->
        let function_deps = initializeDeps data.function_deps name in
        let data = {data with function_deps} in
        (Mapper.setData state data, [top])
    | _ ->
        (state, [top])

  let mapper = {Mapper.identity with exp; top_stmt}
end

module Location = struct
  let top_stmt_env =
    Mapper.makeEnv
    @@ fun env (s : top_stmt) ->
    match s with {top= TopFunction (def, _); _} -> {env with current_function= Some def} | _ -> env

  let exp_env =
    Mapper.makeEnv @@ fun env (e : exp) -> match e with {e= EIf _; _} -> {env with in_if_exp= true} | _ -> env

  let mapper = {Mapper.identity with top_stmt_env; exp_env}
end

module IfExpressions = struct
  let isSimpleValue = Evaluation_order.isSimpleValue

  let isSimpleIf = Evaluation_order.isSimpleIf

  let bindToTemp env state (e : exp) =
    let {t; loc; _} : exp = e in
    let state, tick = getTick env state in
    let temp = "_if_temp_" ^ string_of_int tick in
    let decl_stmt = {s= StmtDecl ({d= DId (temp, None); t; loc}, None); loc} in
    let bind_stmt = {s= StmtBind ({l= LId temp; t; loc}, e); loc} in
    (reapply (Mapper.pushStmts state [decl_stmt; bind_stmt]), {e= EId temp; t; loc})

  (* The arguments are passed by reference but an if-expression is a value: without a variable of its
     own, the function would change the value that was selected *)
  let rec bindArgument env state (arg : exp) =
    match arg.e with
    | EIf _ when Effects.isAggregate arg.t ->
        bindToTemp env state arg
    | EMember (e, name) when Effects.isAggregate arg.t ->
        let state, e' = bindArgument env state e in
        (state, if e' == e then arg else {arg with e= EMember (e', name)})
    | EIndex {e; index} when Effects.isAggregate arg.t ->
        let state, e' = bindArgument env state e in
        (state, if e' == e then arg else {arg with e= EIndex {e= e'; index}})
    | _ ->
        (state, arg)

  let stmt_env =
    Mapper.makeEnv
    @@ fun env (s : stmt) ->
    match s with
    | {s= StmtBind (_, {e= EIf _; _}); _} ->
        {env with bound_if= true}
    | {s= StmtReturn {e= EIf _; _}; _} ->
        {env with bound_if= true}
    | _ ->
        env

  (* An if-expression bound to a variable or returned becomes an if-statement. Its branches can
     hold if-expressions of their own, so they are split here as well: the pass loop would
     otherwise need one round per nesting level and give up on deeply nested expressions. *)
  let rec splitIf (s : stmt) : stmt =
    match s with
    | {s= StmtBind (lhs, {e= EIf {cond; then_; else_}; _}); loc} ->
        let then_ = splitIf {s= StmtBind (lhs, then_); loc} in
        let else_ = splitIf {s= StmtBind (lhs, else_); loc} in
        {s= StmtIf (cond, then_, Some else_); loc}
    | {s= StmtReturn {e= EIf {cond; then_; else_}; _}; loc} ->
        let then_ = splitIf {s= StmtReturn then_; loc} in
        let else_ = splitIf {s= StmtReturn else_; loc} in
        {s= StmtIf (cond, then_, Some else_); loc}
    | _ ->
        s

  let stmt =
    Mapper.makeExpander
    @@ fun _env state (s : stmt) ->
    match s with
    (* if (false) -> else *)
    | {s= StmtIf ({e= EBool false; _}, _, Some else_); _} ->
        (reapply state, [else_])
    (* if (true) -> then *)
    | {s= StmtIf ({e= EBool true; _}, then_, _); _} ->
        (reapply state, [then_])
    (* Convert else if (true) -> else*)
    | {s= StmtIf (cond, then_, Some {s= StmtIf ({e= EBool true; _}, else_, None); _}); loc} ->
        (reapply state, [C.sif ~loc cond then_ (Some else_)])
    | {s= StmtBind (_, {e= EIf _; _}); _} | {s= StmtReturn {e= EIf _; _}; _} ->
        (reapply state, [splitIf s])
    | _ ->
        (state, [s])

  let exp =
    Mapper.make
    @@ fun env state (e : exp) ->
    match e with
    (* Evaluates if-expressions with constant condition *)
    | {e= EIf {cond= {e= EBool cond; _}; then_; else_}; _} ->
        (reapply state, if cond then then_ else else_)
    (* Preserve simple if-expressions as ternary operators *)
    | {e= EIf _; _} when isSimpleIf e ->
        (state, e)
    (* Bind if-expressions to a variable in function context *)
    | {e= EIf _; _} when (not env.in_if_exp) && (not env.bound_if) && env.in_function ->
        bindToTemp env state e
    | {e= ECall {path; args}; _} when (not env.in_if_exp) && env.in_function && not (Builtin.is_pure_name path) ->
        let state, args' = CCList.fold_left_map (bindArgument env) state args in
        (state, if CCList.for_all2 ( == ) args args' then e else {e with e= ECall {path; args= args'}})
    | _ ->
        (state, e)

  let mapper = {Mapper.identity with stmt; exp; stmt_env}
end

module LiteralRecords = struct
  let stmt_env =
    Mapper.makeEnv
    @@ fun env (s : stmt) ->
    match s with {s= StmtBind (_, {e= ERecord _; _}); _} -> {env with bound_record= true} | _ -> env

  let top_stmt_env =
    Mapper.makeEnv
    @@ fun env (s : top_stmt) ->
    match s with {top= TopConstant (_, _, _, {e= ERecord _; _}, _); _} -> {env with bound_record= true} | _ -> env

  let exp =
    Mapper.make
    @@ fun env state (e : exp) ->
    match e with
    (* Bind records to a variable in the context of functions *)
    | {e= ERecord _; t; loc} when (not env.in_if_exp) && (not env.bound_record) && env.in_function ->
        let state, tick = getTick env state in
        let temp = "_record_" ^ string_of_int tick in
        let temp_e = {e= EId temp; t; loc} in
        let decl_stmt = {s= StmtDecl ({d= DId (temp, None); t; loc}, None); loc} in
        let bind_stmt = {s= StmtBind ({l= LId temp; t; loc}, e); loc} in
        let state = Mapper.pushStmts state [decl_stmt; bind_stmt] in
        (reapply state, temp_e)
    | {e= ERecord _; t; loc} when (not env.in_if_exp) && not env.bound_record ->
        let state, tick = getTick env state in
        let temp = "_record_" ^ string_of_int tick in
        let temp_e = {e= EId temp; t; loc} in
        let constant_decl = {top= TopConstant (temp, None, t, e, None); loc} in
        let state = Mapper.pushTopStmts state [constant_decl] in
        (reapply state, temp_e)
    | _ ->
        (state, e)

  let mapper = {Mapper.identity with exp; stmt_env; top_stmt_env}
end

module Markers = struct
  let top_stmt_env =
    Mapper.makeEnv
    @@ fun env (s : top_stmt) -> match s with {top= TopFunction _; _} -> {env with in_function= true} | _ -> env

  let mapper = {Mapper.identity with top_stmt_env}
end

module LiteralArrays = struct
  let stmt_env =
    Mapper.makeEnv
    @@ fun env (s : stmt) ->
    match s with {s= StmtBind (_, {e= EArray _; _}); _} -> {env with bound_array= true} | _ -> env

  let top_stmt_env =
    Mapper.makeEnv
    @@ fun env (s : top_stmt) ->
    match s with {top= TopConstant (_, _, _, {e= EArray _; _}, _); _} -> {env with bound_array= true} | _ -> env

  let exp =
    Mapper.make
    @@ fun env state (e : exp) ->
    match e with
    (* Bind arrays to a variable *)
    | {e= EArray _; t; loc} when (not env.in_if_exp) && (not env.bound_array) && env.in_function ->
        let state, tick = getTick env state in
        let temp = "_array_" ^ string_of_int tick in
        let temp_e = {e= EId temp; t; loc} in
        let decl_stmt = {s= StmtDecl ({d= DId (temp, None); t; loc}, None); loc} in
        let bind_stmt = {s= StmtBind ({l= LId temp; t; loc}, e); loc} in
        let state = Mapper.pushStmts state [decl_stmt; bind_stmt] in
        (reapply state, temp_e)
    | _ ->
        (state, e)

  let mapper = {Mapper.identity with exp; stmt_env; top_stmt_env}
end

module Tuples = struct
  let literal_source (e : exp) = match e.e with EBool _ | EInt _ | EReal _ | EFixed _ | EString _ -> true | _ -> false

  let simple_parallel_source (e : exp) = literal_source e || Option.is_some (Path.of_exp e)

  let make_parallel_temps env state loc copies =
    let temp state ((l : lexp), _) =
      let state, tick = getTick env state in
      (state, ("_t_temp_" ^ string_of_int tick, l.t))
    in
    let state, temp_list = CCList.fold_left_map temp state copies in
    let decl = CCList.map (fun (n, t) -> {s= StmtDecl ({d= DId (n, None); loc; t}, None); loc}) temp_list in
    let bindings1 =
      CCList.map2 (fun (l, _) (_, (r : exp)) -> {s= StmtBind ({l= LId l; t= r.t; loc= r.loc}, r); loc}) temp_list copies
    in
    let bindings2 =
      CCList.map2
        (fun ((l : lexp), _) (r, _) -> {s= StmtBind (l, {e= EId r; t= l.t; loc= l.loc}); loc})
        copies temp_list
    in
    (state, decl @ bindings1 @ bindings2)

  (* Emits a copy once its destination cannot overlap any value still to be
     read. Only a remaining cycle, such as [x,y = y,x], is spilled to temps. *)
  let schedule_parallel_copies env state loc copies =
    let source_paths pending = CCList.filter_map (fun (_, rhs) -> Path.of_exp rhs) pending in
    let ready pending (lhs, _) =
      match Path.of_lexp lhs with
      | Some destination ->
          not (CCList.exists (Path.may_alias destination) (source_paths pending))
      | None ->
          false
    in
    let rec loop emitted pending =
      match CCList.find_opt (ready pending) pending with
      | Some ((lhs, rhs) as scheduled) ->
          let pending = CCList.filter (fun copy -> copy != scheduled) pending in
          loop ({s= StmtBind (lhs, rhs); loc} :: emitted) pending
      | None ->
          (CCList.rev emitted, pending)
    in
    (* A copy of a location onto itself is already satisfied and must not keep
       other copies waiting. *)
    let is_self_copy (lhs, rhs) =
      match (Path.of_lexp lhs, Path.of_exp rhs) with Some lhs, Some rhs -> Path.equal lhs rhs | _ -> false
    in
    let scheduled, cyclic = loop [] (CCList.filter (fun copy -> not (is_self_copy copy)) copies) in
    if cyclic = [] then (state, scheduled)
    else
      let state, temps = make_parallel_temps env state loc cyclic in
      (state, scheduled @ temps)

  let stmt_env =
    Mapper.makeEnv
    @@ fun env (s : stmt) ->
    match s with
    (* Mark bound multi-return functions as bound *)
    | {s= StmtBind (_, {e= ECall _; t= {t= TTuple _; _}; _}); _} ->
        {env with bound_call= true}
    | _ ->
        env

  let exp =
    Mapper.make
    @@ fun env state (e : exp) ->
    match e with
    (* bind multi-return function calls *)
    | {e= ECall _; t= {t= TTuple elems; _} as t; loc} when (not env.bound_call) && not env.in_if_exp ->
        let temp state (t : type_) =
          let state, tick = getTick env state in
          (state, ("_call_temp_" ^ string_of_int tick, t))
        in
        let state, temp = CCList.fold_left_map temp state elems in
        let decl_stmt = CCList.map (fun (name, t) -> {s= StmtDecl ({d= DId (name, None); t; loc}, None); loc}) temp in
        let temp_l = CCList.map (fun (name, t) -> {l= LId name; t; loc}) temp in
        let bind_stmt = {s= StmtBind ({l= LTuple temp_l; t; loc}, e); loc} in
        let state = Mapper.pushStmts state (decl_stmt @ [bind_stmt]) in
        let temp_e = CCList.map (fun (name, t) -> {e= EId name; t; loc}) temp in
        (reapply state, {e= ETuple temp_e; t; loc})
    | _ ->
        (state, e)

  let stmt =
    Mapper.makeExpander
    @@ fun env state (s : stmt) ->
    match s with
    (* split tuple assings *)
    | {s= StmtBind (({l= LTuple l_elems; _} as lhs), ({e= ETuple r_elems; _} as rhs)); loc} ->
        let l = GetVariables.in_lexp lhs in
        let r = GetVariables.in_exp rhs in
        let d = Set.inter l r in
        if Set.is_empty d then
          let bindings = CCList.map2 (fun l r -> {s= StmtBind (l, r); loc}) l_elems r_elems in
          (reapply state, bindings)
        else if
          CCList.for_all (fun l -> Option.is_some (Path.of_lexp l)) l_elems
          && CCList.for_all simple_parallel_source r_elems
        then
          let copies = CCList.combine l_elems r_elems in
          let state, stmts = schedule_parallel_copies env state loc copies in
          (reapply state, stmts)
        else
          let state, stmts = make_parallel_temps env state loc (CCList.combine l_elems r_elems) in
          (reapply state, stmts)
    (* bind multi return calls to the context *)
    | {s= StmtBind (({l= LTuple elems; _} as lhs), ({e= ECall {path; args= ctx :: _}; loc= rloc; _} as rhs)); loc} ->
        let bindings =
          CCList.mapi
            (fun i (l : lexp) ->
              let r = {e= EMember (ctx, path ^ "_ret_" ^ string_of_int i); t= l.t; loc= l.loc} in
              {s= StmtBind (l, r); loc} )
            elems
        in
        let s = {s= StmtBind ({lhs with l= LWild}, {rhs with t= {t= TVoid None; const= false; loc= rloc}}); loc} in
        (reapply state, s :: bindings)
    (* split a tuple variable into its elements; a variable can be read repeatedly without side effects *)
    | {s= StmtBind ({l= LTuple elems; _}, ({e= EId _; t= {t= TTuple _; _}; _} as rhs)); loc} ->
        let bindings =
          CCList.mapi (fun i (l : lexp) -> {s= StmtBind (l, {rhs with e= ETMember (rhs, i); t= l.t}); loc}) elems
        in
        (reapply state, bindings)
    (* multi return calls bound to a tuple variable *)
    | { s=
          StmtBind
            (({l= LId _; t= {t= TTuple types; _}; _} as lhs), ({e= ECall {path; args= ctx :: _}; loc= rloc; _} as rhs))
      ; loc } ->
        let tuple_elems =
          CCList.mapi (fun i (t : type_) -> {e= EMember (ctx, path ^ "_ret_" ^ string_of_int i); t; loc}) types
        in
        let s = {s= StmtBind ({lhs with l= LWild}, {rhs with t= {t= TVoid None; const= false; loc= rloc}}); loc} in
        let binding = {s= StmtBind (lhs, {e= ETuple tuple_elems; t= rhs.t; loc= rhs.loc}); loc} in
        (reapply state, s :: [binding])
    (* Remove the return type of calls bound to wild *)
    | {s= StmtBind ({l= LWild; _}, {e= ECall _; t= {t= TVoid _; _}; _}); _} ->
        (state, [s])
    | {s= StmtBind (({l= LWild; _} as lhs), ({e= ECall _; loc= rloc; _} as rhs)); loc} ->
        let s =
          {s= StmtBind ({lhs with l= LWild}, {rhs with t= {t= TVoid (Some [rhs.t]); const= false; loc= rloc}}); loc}
        in
        (reapply state, [s])
    (* Bind returned tupples to the environment *)
    | {s= StmtReturn {e= ETuple elems; loc= eloc; _}; loc} ->
        let name, ctx_name, ctx_t = currentFunction env in
        let ctx = {l= LId ctx_name; t= ctx_t; loc} in
        let bindings =
          CCList.mapi
            (fun i (r : exp) ->
              let l = {l= LMember (ctx, name ^ "_ret_" ^ string_of_int i); t= r.t; loc= r.loc} in
              {s= StmtBind (l, r); loc} )
            elems
        in
        let s = {s= StmtReturn {e= EUnit; t= {t= TVoid None; const= false; loc}; loc= eloc}; loc} in
        (reapply state, bindings @ [s])
    (* Bind returned single variable tuple to the environment *)
    | {s= StmtReturn ({e= EId _; loc= eloc; t= {t= TTuple types; _}} as ret); loc} ->
        let name, ctx_name, ctx_t = currentFunction env in
        let ctx = {l= LId ctx_name; t= ctx_t; loc} in
        let bindings =
          CCList.mapi
            (fun i (t : type_) ->
              let l = {l= LMember (ctx, name ^ "_ret_" ^ string_of_int i); t; loc} in
              {s= StmtBind (l, {e= ETMember (ret, i); t; loc= ret.loc}); loc} )
            types
        in
        let s = {s= StmtReturn {e= EUnit; t= {t= TVoid None; const= false; loc}; loc= eloc}; loc} in
        (reapply state, bindings @ [s])
    | _ ->
        (state, [s])

  let top_stmt =
    Mapper.makeExpander
    @@ fun _env state (top : top_stmt) ->
    match top with
    | {top= TopFunction (({t= args_t, {t= TTuple elems; loc= tloc; _}; _} as def), body); loc} ->
        let def = {def with t= (args_t, {t= TVoid (Some elems); const= false; loc= tloc})} in
        (state, [{top= TopFunction (def, body); loc}])
    | _ ->
        (state, [top])

  let mapper = {Mapper.identity with stmt; stmt_env; exp; top_stmt}
end

(* The code generators have no literal for NaN, so an expression that folds to NaN is left for
   the target to compute at run time. *)
let isNaNLiteral (e : exp) = match e.e with EReal v | EFixed v -> Float.is_nan v | _ -> false

module FoldBuiltins = struct
  let fold env state (e : exp) =
    match e with
    | {e= ECall {path= "pi"; args= []}; _} ->
        (reapply state, {e with e= EReal Float.pi})
    | {e= ECall {path= "exp"; args= [{e= EReal v; _}]}; _} ->
        (reapply state, {e with e= EReal (exp v)})
    | {e= ECall {path= "exp"; args= [{e= EFixed v; _}]}; _} ->
        (reapply state, {e with e= EFixed (exp v)})
    | {e= ECall {path= "sin"; args= [{e= EReal v; _}]}; _} ->
        (reapply state, {e with e= EReal (sin v)})
    | {e= ECall {path= "sin"; args= [{e= EFixed v; _}]}; _} ->
        (reapply state, {e with e= EFixed (sin v)})
    | {e= ECall {path= "cos"; args= [{e= EReal v; _}]}; _} ->
        (reapply state, {e with e= EReal (cos v)})
    | {e= ECall {path= "cos"; args= [{e= EFixed v; _}]}; _} ->
        (reapply state, {e with e= EFixed (cos v)})
    | {e= ECall {path= "abs"; args= [{e= EReal v; _}]}; _} ->
        (reapply state, {e with e= EReal (Float.abs v)})
    | {e= ECall {path= "abs"; args= [{e= EFixed v; _}]}; _} ->
        (reapply state, {e with e= EFixed (Float.abs v)})
    | {e= ECall {path= "sqrt"; args= [{e= EReal v; _}]}; _} ->
        (reapply state, {e with e= EReal (sqrt v)})
    | {e= ECall {path= "sqrt"; args= [{e= EFixed v; _}]}; _} ->
        (reapply state, {e with e= EFixed (sqrt v)})
    (* tan *)
    | {e= ECall {path= "tan"; args= [{e= EReal v; _}]}; _} ->
        (reapply state, {e with e= EReal (tan v)})
    | {e= ECall {path= "tan"; args= [{e= EFixed v; _}]}; _} ->
        (reapply state, {e with e= EFixed (tan v)})
    (* tanh *)
    | {e= ECall {path= "tanh"; args= [{e= EReal v; _}]}; _} ->
        (reapply state, {e with e= EReal (tanh v)})
    | {e= ECall {path= "tanh"; args= [{e= EFixed v; _}]}; _} ->
        (reapply state, {e with e= EFixed (tanh v)})
    (* sinh *)
    | {e= ECall {path= "sinh"; args= [{e= EReal v; _}]}; _} ->
        (reapply state, {e with e= EReal (sinh v)})
    | {e= ECall {path= "sinh"; args= [{e= EFixed v; _}]}; _} ->
        (reapply state, {e with e= EFixed (sinh v)})
    (* cosh *)
    | {e= ECall {path= "cosh"; args= [{e= EReal v; _}]}; _} ->
        (reapply state, {e with e= EReal (cosh v)})
    | {e= ECall {path= "cosh"; args= [{e= EFixed v; _}]}; _} ->
        (reapply state, {e with e= EFixed (cosh v)})
    (* asin *)
    | {e= ECall {path= "asin"; args= [{e= EReal v; _}]}; _} ->
        (reapply state, {e with e= EReal (asin v)})
    | {e= ECall {path= "asin"; args= [{e= EFixed v; _}]}; _} ->
        (reapply state, {e with e= EFixed (asin v)})
    (* acos *)
    | {e= ECall {path= "acos"; args= [{e= EReal v; _}]}; _} ->
        (reapply state, {e with e= EReal (acos v)})
    | {e= ECall {path= "acos"; args= [{e= EFixed v; _}]}; _} ->
        (reapply state, {e with e= EFixed (acos v)})
    (* atan *)
    | {e= ECall {path= "atan"; args= [{e= EReal v; _}]}; _} ->
        (reapply state, {e with e= EReal (atan v)})
    | {e= ECall {path= "atan"; args= [{e= EFixed v; _}]}; _} ->
        (reapply state, {e with e= EFixed (atan v)})
    (* atan2 *)
    | {e= ECall {path= "atan2"; args= [{e= EReal y; _}; {e= EReal x; _}]}; _} ->
        (reapply state, {e with e= EReal (atan2 y x)})
    | {e= ECall {path= "atan2"; args= [{e= EFixed y; _}; {e= EFixed x; _}]}; _} ->
        (reapply state, {e with e= EFixed (atan2 y x)})
    (* pow *)
    | {e= ECall {path= "pow"; args= [{e= EReal b; _}; {e= EReal p; _}]}; _} ->
        (reapply state, {e with e= EReal (Float.pow b p)})
    | {e= ECall {path= "pow"; args= [{e= EFixed b; _}; {e= EFixed p; _}]}; _} ->
        (reapply state, {e with e= EFixed (Float.pow b p)})
    (* log *)
    | {e= ECall {path= "log"; args= [{e= EReal v; _}]}; _} ->
        (reapply state, {e with e= EReal (log v)})
    | {e= ECall {path= "log"; args= [{e= EFixed v; _}]}; _} ->
        (reapply state, {e with e= EFixed (log v)})
    (* log10 *)
    | {e= ECall {path= "log10"; args= [{e= EReal v; _}]}; _} ->
        (reapply state, {e with e= EReal (log10 v)})
    | {e= ECall {path= "log10"; args= [{e= EFixed v; _}]}; _} ->
        (reapply state, {e with e= EFixed (log10 v)})
    (* floor *)
    | {e= ECall {path= "floor"; args= [{e= EReal v; _}]}; _} ->
        (reapply state, {e with e= EReal (floor v)})
    | {e= ECall {path= "floor"; args= [{e= EFixed v; _}]}; _} ->
        (reapply state, {e with e= EFixed (floor v)})
    (* ceil *)
    | {e= ECall {path= "ceil"; args= [{e= EReal v; _}]}; _} ->
        (reapply state, {e with e= EReal (ceil v)})
    | {e= ECall {path= "ceil"; args= [{e= EFixed v; _}]}; _} ->
        (reapply state, {e with e= EFixed (ceil v)})
    (* min *)
    | {e= ECall {path= "min"; args= [{e= EReal a; _}; {e= EReal b; _}]}; _} ->
        (reapply state, {e with e= EReal (Float.min a b)})
    | {e= ECall {path= "min"; args= [{e= EFixed a; _}; {e= EFixed b; _}]}; _} ->
        (reapply state, {e with e= EFixed (Float.min a b)})
    | {e= ECall {path= "min"; args= [{e= EInt a; _}; {e= EInt b; _}]}; _} ->
        (reapply state, {e with e= EInt (Int.min a b)})
    (* max *)
    | {e= ECall {path= "max"; args= [{e= EReal a; _}; {e= EReal b; _}]}; _} ->
        (reapply state, {e with e= EReal (Float.max a b)})
    | {e= ECall {path= "max"; args= [{e= EFixed a; _}; {e= EFixed b; _}]}; _} ->
        (reapply state, {e with e= EFixed (Float.max a b)})
    | {e= ECall {path= "max"; args= [{e= EInt a; _}; {e= EInt b; _}]}; _} ->
        (reapply state, {e with e= EInt (Int.max a b)})
    (* clip *)
    | {e= ECall {path= "clip"; args= [{e= EReal v; _}; {e= EReal lo; _}; {e= EReal hi; _}]}; _} ->
        (reapply state, {e with e= EReal (Float.max lo (Float.min v hi))})
    | {e= ECall {path= "clip"; args= [{e= EFixed v; _}; {e= EFixed lo; _}; {e= EFixed hi; _}]}; _} ->
        (reapply state, {e with e= EFixed (Float.max lo (Float.min v hi))})
    | {e= ECall {path= "clip"; args= [{e= EInt v; _}; {e= EInt lo; _}; {e= EInt hi; _}]}; _} ->
        (reapply state, {e with e= EInt (Int.max lo (Int.min v hi))})
    (* not *)
    | {e= ECall {path= "not"; args= [e1]}; loc; _} ->
        (reapply state, {e with e= EOp (OpEq, e1, {e= EBool false; t= {t= TBool; const= false; loc}; loc})})
    | {e= ECall {path= "size"; args= [{t= {t= TArray (size, _); _}; _}]}; loc; _} ->
        (reapply state, {e with e= EInt size; loc})
    | {e= ECall {path= "length"; args= [{e= EString str; _}]}; loc; _} ->
        (reapply state, {e with e= EInt (String.length str); loc})
    | {e= ECall {path= "samplerate"; args= []}; _} -> (
      match env.args.fs with Some fs -> (reapply state, {e with e= EReal fs}) | None -> (state, e) )
    | _ ->
        (state, e)

  let exp =
    Mapper.make
    @@ fun env state (e : exp) ->
    let folded_state, folded = fold env state e in
    if isNaNLiteral folded then (state, e) else (folded_state, folded)

  let mapper = {Mapper.identity with exp}
end

(* Replaces a scalar type by another one, also inside of the composed types. The records are converted
   once, since the type of every expression that uses a record contains all its members. *)
let replaceType ~(from : type_d_) ~(into : type_d_) : type_ -> type_ =
  let converted : (string, struct_descr * struct_descr) Hashtbl.t = Hashtbl.create 16 in
  let rec convert (t : type_) : type_ =
    match t.t with
    | TArray (dim, elem) ->
        let elem' = convert elem in
        if elem' == elem then t else {t with t= TArray (dim, elem')}
    | TList elem ->
        let elem' = convert elem in
        if elem' == elem then t else {t with t= TList elem'}
    | TTuple elems ->
        let elems' = convertList elems in
        if elems' == elems then t else {t with t= TTuple elems'}
    | TVoid (Some elems) ->
        let elems' = convertList elems in
        if elems' == elems then t else {t with t= TVoid (Some elems')}
    | TStruct descr ->
        let descr' = convertStruct descr in
        if descr' == descr then t else {t with t= TStruct descr'}
    | TVoid None | TInt | TInt16 | TReal | TString | TBool | TFix16 | TEmptyType ->
        if t.t = from then {t with t= into} else t
  and convertList (elems : type_ list) : type_ list =
    let elems' = CCList.map convert elems in
    if CCList.equal ( == ) elems elems' then elems else elems'
  and convertStruct (descr : struct_descr) : struct_descr =
    match Hashtbl.find_opt converted descr.path with
    | Some (original, result) when descr.members == original.members || descr.members == result.members ->
        result
    | Some _ | None ->
        let convertMember ((name, t, tags, loc) as member : member) : member =
          let t' = convert t in
          if t' == t then member else (name, t', tags, loc)
        in
        let members = CCList.map convertMember descr.members in
        let result = if CCList.equal ( == ) members descr.members then descr else {descr with members} in
        Hashtbl.replace converted descr.path (descr, result) ;
        result
  in
  convert

module Cast = struct
  let exp =
    Mapper.make
    @@ fun env state (e : exp) ->
    match e with
    | {e= ECall {path= "fix16"; args= [({t= {t= TFix16; _}; _} as e1)]}; _} ->
        (reapply state, e1)
    | {e= ECall {path= "real"; args= [({t= {t= TReal; _}; _} as e1)]}; _} ->
        (reapply state, e1)
    | {e= ECall {path= "int"; args= [({t= {t= TInt; _}; _} as e1)]}; _} ->
        (reapply state, e1)
    | {e= ECall {path= "bool"; args= [({t= {t= TBool; _}; _} as e1)]}; _} ->
        (reapply state, e1)
    (* casting constant inputs *)
    | {e= ECall {path= "fix16"; args= [({e= EReal v; _} as e1)]}; t; _} ->
        (reapply state, {e1 with e= EFixed v; t})
    | {e= ECall {path= "fix16"; args= [({e= EInt i; _} as e1)]}; t; _} ->
        (reapply state, {e1 with e= EFixed (float_of_int i); t})
    | {e= ECall {path= "fix16"; args= [({e= EBool b; _} as e1)]}; t; _} ->
        (reapply state, {e1 with e= EFixed (if b then 1.0 else 0.0); t})
    | {e= ECall {path= "real"; args= [({e= EFixed v; _} as e1)]}; t; _} ->
        (reapply state, {e1 with e= EReal v; t})
    | {e= ECall {path= "real"; args= [({e= EInt i; _} as e1)]}; t; _} ->
        (reapply state, {e1 with e= EReal (float_of_int i); t})
    | {e= ECall {path= "real"; args= [({e= EBool b; _} as e1)]}; t; _} ->
        (reapply state, {e1 with e= EReal (if b then 1.0 else 0.0); t})
    | {e= ECall {path= "int"; args= [({e= EFixed v; _} as e1)]}; t; _} ->
        (reapply state, {e1 with e= EInt (int_of_float v); t})
    | {e= ECall {path= "int"; args= [({e= EReal v; _} as e1)]}; t; _} ->
        (reapply state, {e1 with e= EInt (int_of_float v); t})
    | {e= ECall {path= "int"; args= [({e= EBool b; _} as e1)]}; t; _} ->
        (reapply state, {e1 with e= EInt (if b then 1 else 0); t})
    | {e= ECall {path= "bool"; args= [({e= EFixed v; _} as e1)]}; t; _} ->
        (reapply state, {e1 with e= EBool (v <> 0.0); t})
    | {e= ECall {path= "bool"; args= [({e= EReal v; _} as e1)]}; t; _} ->
        (reapply state, {e1 with e= EBool (v <> 0.0); t})
    | {e= ECall {path= "bool"; args= [({e= EInt v; _} as e1)]}; t; _} ->
        (reapply state, {e1 with e= EBool (v <> 0); t})
    (* Convert real type *)
    | {e= EReal n; loc; _} when env.args.real = Fixed ->
        (reapply state, C.efix16 ~loc n)
    | _ ->
        (state, e)

  let whole_type () =
    let convert = replaceType ~from:TReal ~into:TFix16 in
    Mapper.make (fun _env state t -> (state, convert t))

  let mapper (real : Util.Args.real_format) =
    match real with
    | Float ->
        {Mapper.identity with exp}
    | Fixed ->
        {Mapper.identity with exp; whole_type= whole_type ()}
end

(* Lowers fix16 to real. The Java backend has no fixed-point representation, and there is
   nothing to gain from one on the JVM: the Q16.16 multiply needs a 64-bit intermediate, so
   the fix16 form of a table lookup measures slower than the float form even before the
   conversions at its boundary. Lowering here, before any table code is generated, also keeps
   the backend from needing a second copy of the fixed-point math runtime.

   Types are rewritten first by the mapper, so by the time an expression is visited its own
   type and its arguments' types are already real. *)
module Fix16ToReal = struct
  let exp =
    Mapper.make
    @@ fun _env state (e : exp) ->
    match e with
    | {e= EFixed n; t; loc} ->
        (state, {e= EReal n; t; loc})
    (* A fix16 cast of something already real is nothing; of anything else it is the
       corresponding real cast. The identity casts the rewrite leaves behind are dropped the
       same way Simplify does, since that pass has already run by this point. *)
    | {e= ECall {path= "fix16" | "real"; args= [({t= {t= TReal; _}; _} as arg)]}; _} ->
        (state, arg)
    | {e= ECall {path= "fix16"; args= [arg]}; t; loc} ->
        (state, {e= ECall {path= "real"; args= [arg]}; t; loc})
    | _ ->
        (state, e)

  let mapper () =
    let convert = replaceType ~from:TFix16 ~into:TReal in
    {Mapper.identity with exp; whole_type= Mapper.make (fun _env state t -> (state, convert t))}

  let run (prog : prog) : prog =
    let _, prog = Mapper.prog (mapper ()) () (Mapper.defaultState ()) prog in
    prog
end

module Canonize = struct
  module ExpMap = CCMap.Make (struct
    type t = exp

    let compare = Compare.exp
  end)

  (* Whether evaluating the expression calls a function that can have effects. Two such operands
     are never swapped, since that changes the order of the effects. *)
  let hasEffects (e : exp) : bool = not (Effects.isPure Effects.unknown_program e)

  let canSwap e1 e2 = not (hasEffects e1 && hasEffects e2)

  let compare_exp e1 e2 =
    match (e1.e, e2.e) with
    | EInt n1, EInt n2 ->
        compare n1 n2
    | EInt _, _ ->
        -1
    | EBool n1, EBool n2 ->
        compare n1 n2
    | EBool _, _ ->
        -1
    | EReal n1, EReal n2 ->
        compare n1 n2
    | EReal _, _ ->
        -1
    | _ ->
        compare e1 e2

  let isOperation op (e : exp) = match e.e with EOp (e_op, _, _) -> e_op = op | _ -> false

  (* The operands of nested operations with the same operator, from left to right *)
  let rec operands op (e : exp) (rest : exp list) : exp list =
    match e.e with EOp (e_op, e1, e2) when e_op = op -> operands op e1 (operands op e2 rest) | _ -> e :: rest

  let rec isRightNested op (e : exp) =
    match e.e with EOp (e_op, e1, e2) when e_op = op -> (not (isOperation op e1)) && isRightNested op e2 | _ -> true

  (* Sorts by swapping only the consecutive operands that can be swapped *)
  let rec sortWithEffects (elems : exp list) : exp list =
    let swap e1 rest =
      match rest with e2 :: tail when compare_exp e1 e2 > 0 && canSwap e1 e2 -> e2 :: e1 :: tail | _ -> e1 :: rest
    in
    let sorted = CCList.fold_right swap elems [] in
    if CCList.equal ( == ) sorted elems then elems else sortWithEffects sorted

  let sortOperands (elems : exp list) : exp list =
    if CCList.count hasEffects elems > 1 then sortWithEffects elems else CCList.stable_sort compare_exp elems

  let zeroOf (t : type_) loc : exp option =
    match t.t with
    | TInt ->
        Some (C.eint ~loc 0)
    | TReal ->
        Some (C.ereal ~loc 0.0)
    | TFix16 ->
        Some (C.efix16 ~loc 0.0)
    | _ ->
        None

  (* The number of times that each value is added and subtracted *)
  let countTerms (elems : exp list) : (int * int) ExpMap.t =
    let add key (added, subtracted) counts =
      let total_added, total_subtracted = Option.value ~default:(0, 0) (ExpMap.find_opt key counts) in
      ExpMap.add key (total_added + added, total_subtracted + subtracted) counts
    in
    CCList.fold_left
      (fun counts (e : exp) ->
        match e.e with EUnOp (UOpNeg, value) -> add value (0, 1) counts | _ -> add e (1, 0) counts )
      ExpMap.empty elems

  let isNegation (e : exp) = match e.e with EUnOp (UOpNeg, _) -> true | _ -> false

  (* Removes the pairs of simple values 'x' and '-x' from the operands of an addition *)
  let cancelTerms (elems : exp list) : exp list =
    let pairs = ExpMap.map (fun (added, subtracted) -> min added subtracted) (countTerms elems) in
    let keep (to_add, to_subtract, kept) (e : exp) =
      let remaining value counts =
        if IfExpressions.isSimpleValue value then Option.value ~default:0 (ExpMap.find_opt value counts) else 0
      in
      match e.e with
      | EUnOp (UOpNeg, value) when remaining value to_subtract > 0 ->
          (to_add, ExpMap.add value (remaining value to_subtract - 1) to_subtract, kept)
      | _ when remaining e to_add > 0 ->
          (ExpMap.add e (remaining e to_add - 1) to_add, to_subtract, kept)
      | _ ->
          (to_add, to_subtract, e :: kept)
    in
    let _, _, kept = CCList.fold_left keep (pairs, pairs, []) elems in
    CCList.rev kept

  (* Rewrites a chain of additions or multiplications as 'e1 op (e2 op (e3 op ...))' with its operands
     sorted and without the terms that cancel each other. Returns None if it already has that form. *)
  let canonicalChain op (e : exp) : exp option =
    let elems = operands op e [] in
    let zero = if op = OpAdd then zeroOf e.t e.loc else None in
    let terms = if Option.is_some zero && CCList.exists isNegation elems then cancelTerms elems else elems in
    let sorted = sortOperands terms in
    if isRightNested op e && CCList.equal ( == ) elems sorted then None
    else
      let combine (e1 : exp) (e2 : exp) = {e= EOp (op, e1, e2); t= e2.t; loc= Util.Loc.merge e1.loc e2.loc} in
      match CCList.rev sorted with
      | last :: rest ->
          Some (CCList.fold_left (fun acc e -> combine e acc) last rest)
      | [] ->
          zero

  let rec negate (e : exp) : exp =
    match e.e with
    | EOp (OpAdd, e1, e2) ->
        {e with e= EOp (OpAdd, negate e1, negate e2)}
    | _ ->
        {e with e= EUnOp (UOpNeg, e)}

  let exp =
    Mapper.make
    @@ fun env state (e : exp) ->
    match e with
    (* The operations of int16 saturate, so the order of the operands changes the result *)
    | {t= {t= TInt16; _}; _} ->
        (state, e)
    (* do not modify string addition *)
    | {e= EOp (OpAdd, {t= {t= TString; _}; _}, _); _} ->
        (state, e)
    (* The chain is rewritten as a whole when its first operator is visited *)
    | {e= EOp (((OpAdd | OpMul) as op), _, _); _} when env.parent_op = Some op ->
        (state, e)
    | {e= EOp (((OpAdd | OpMul) as op), _, _); _} -> (
      match canonicalChain op e with Some e -> (reapply state, e) | None -> (state, e) )
    (* e1 - e2 -> e1 + (-e2) *)
    | {e= EOp (OpSub, e1, e2); _} ->
        (reapply state, {e with e= EOp (OpAdd, e1, {e2 with e= EUnOp (UOpNeg, e2)})})
    (* - (e1 * e2) -> (-e1) * e2 *)
    | {e= EUnOp (UOpNeg, {e= EOp (OpMul, e1, e2); _}); _} when isValue e1 ->
        (reapply state, {e with e= EOp (OpMul, {e1 with e= EUnOp (UOpNeg, e1)}, e2)})
    (* - (e1 + e2) -> (-e1) + (-e2) *)
    | {e= EUnOp (UOpNeg, ({e= EOp (OpAdd, _, _); _} as sum)); _} ->
        (reapply state, negate sum)
    | _ ->
        (state, e)

  let exp_env =
    Mapper.makeEnv
    @@ fun env (e : exp) ->
    match e.e with EOp (op, _, _) -> {env with parent_op= Some op} | _ -> {env with parent_op= None}

  let mapper = {Mapper.identity with exp; exp_env}
end

module Simplify = struct
  (* Flipping an ordering operator needs ordered operands: for a NaN both
     [a < b] and [a >= b] are false. Equality is safe on any type. *)
  let negate_condition (cond : exp) =
    let ordered (lhs : exp) = match lhs.t.t with TReal -> false | _ -> true in
    let negate_operator (lhs : exp) = function
      | OpEq ->
          Some OpNe
      | OpNe ->
          Some OpEq
      | OpLt when ordered lhs ->
          Some OpGe
      | OpLe when ordered lhs ->
          Some OpGt
      | OpGt when ordered lhs ->
          Some OpLe
      | OpGe when ordered lhs ->
          Some OpLt
      | _ ->
          None
    in
    let logical_not (cond : exp) = {cond with e= EUnOp (UOpNot, cond)} in
    match cond.e with
    | EOp (op, lhs, rhs) -> (
      match negate_operator lhs op with Some op -> {cond with e= EOp (op, lhs, rhs)} | None -> logical_not cond )
    | EUnOp (UOpNot, e) ->
        e
    | _ ->
        logical_not cond

  let rec discardable_value (e : exp) =
    match e.e with
    | EUnit | EEmptyValue | EBool _ | EInt _ | EReal _ | EFixed _ | EString _ | EId _ ->
        true
    | EMember (base, _) | ETMember (base, _) ->
        discardable_value base
    | _ ->
        false

  (* The value of an operation when it does not fit in the type *)
  let fitInteger (t : type_) (n : int) : int =
    match t.t with
    | TInt16 ->
        CCInt.max (-32768) (CCInt.min 32767 n)
    | TInt | TVoid _ | TReal | TString | TBool | TFix16 | TArray _ | TList _ | TStruct _ | TTuple _ | TEmptyType ->
        int32 n

  let evaluate_op t op e1 e2 =
    match (e1, e2) with
    (* boolean *)
    | {e= EBool n1; _}, {e= EBool n2; _} -> (
      match op with
      | OpEq ->
          Some {e= EBool (n1 = n2); t; loc= Util.Loc.merge e1.loc e2.loc}
      | OpNe ->
          Some {e= EBool (n1 <> n2); t; loc= Util.Loc.merge e1.loc e2.loc}
      | OpLand ->
          Some {e= EBool (n1 && n2); t; loc= Util.Loc.merge e1.loc e2.loc}
      | OpLor ->
          Some {e= EBool (n1 || n2); t; loc= Util.Loc.merge e1.loc e2.loc}
      | _ ->
          None )
    | e, {e= EBool true; loc; _} | {e= EBool true; loc; _}, e -> (
      match op with OpLand -> Some e | OpLor when not (Canonize.hasEffects e) -> Some (C.ebool ~loc true) | _ -> None )
    | e, {e= EBool false; loc; _} | {e= EBool false; loc; _}, e -> (
      match op with OpLand when not (Canonize.hasEffects e) -> Some (C.ebool ~loc false) | OpLor -> Some e | _ -> None )
    (* arithmetic *)
    | {e= EReal n1; _}, {e= EReal n2; _} -> (
      match op with
      | OpAdd ->
          Some {e= EReal (n1 +. n2); t= e1.t; loc= Util.Loc.merge e1.loc e2.loc}
      | OpMul ->
          Some {e= EReal (n1 *. n2); t= e1.t; loc= Util.Loc.merge e1.loc e2.loc}
      | OpSub ->
          Some {e= EReal (n1 -. n2); t= e1.t; loc= Util.Loc.merge e1.loc e2.loc}
      | OpDiv ->
          Some {e= EReal (n1 /. n2); t= e1.t; loc= Util.Loc.merge e1.loc e2.loc}
      | OpEq ->
          Some {e= EBool (n1 = n2); t; loc= Util.Loc.merge e1.loc e2.loc}
      | OpNe ->
          Some {e= EBool (n1 <> n2); t; loc= Util.Loc.merge e1.loc e2.loc}
      | OpLe ->
          Some {e= EBool (n1 <= n2); t; loc= Util.Loc.merge e1.loc e2.loc}
      | OpLt ->
          Some {e= EBool (n1 < n2); t; loc= Util.Loc.merge e1.loc e2.loc}
      | OpGe ->
          Some {e= EBool (n1 >= n2); t; loc= Util.Loc.merge e1.loc e2.loc}
      | OpGt ->
          Some {e= EBool (n1 > n2); t; loc= Util.Loc.merge e1.loc e2.loc}
      | _ ->
          None )
    | {e= EFixed n1; _}, {e= EFixed n2; _} -> (
      match op with
      | OpAdd ->
          Some {e= EFixed (n1 +. n2); t= e1.t; loc= Util.Loc.merge e1.loc e2.loc}
      | OpMul ->
          Some {e= EFixed (n1 *. n2); t= e1.t; loc= Util.Loc.merge e1.loc e2.loc}
      | OpSub ->
          Some {e= EFixed (n1 -. n2); t= e1.t; loc= Util.Loc.merge e1.loc e2.loc}
      | OpDiv ->
          Some {e= EFixed (n1 /. n2); t= e1.t; loc= Util.Loc.merge e1.loc e2.loc}
      | OpEq ->
          Some {e= EBool (n1 = n2); t; loc= Util.Loc.merge e1.loc e2.loc}
      | OpNe ->
          Some {e= EBool (n1 <> n2); t; loc= Util.Loc.merge e1.loc e2.loc}
      | OpLe ->
          Some {e= EBool (n1 <= n2); t; loc= Util.Loc.merge e1.loc e2.loc}
      | OpLt ->
          Some {e= EBool (n1 < n2); t; loc= Util.Loc.merge e1.loc e2.loc}
      | OpGe ->
          Some {e= EBool (n1 >= n2); t; loc= Util.Loc.merge e1.loc e2.loc}
      | OpGt ->
          Some {e= EBool (n1 > n2); t; loc= Util.Loc.merge e1.loc e2.loc}
      | _ ->
          None )
    | {e= EInt n1; _}, {e= EInt n2; _} -> (
      match op with
      | OpAdd ->
          Some {e= EInt (fitInteger e1.t (n1 + n2)); t= e1.t; loc= Util.Loc.merge e1.loc e2.loc}
      | OpMul ->
          Some {e= EInt (fitInteger e1.t (n1 * n2)); t= e1.t; loc= Util.Loc.merge e1.loc e2.loc}
      | OpSub ->
          Some {e= EInt (fitInteger e1.t (n1 - n2)); t= e1.t; loc= Util.Loc.merge e1.loc e2.loc}
      | OpDiv when n2 <> 0 ->
          Some {e= EInt (fitInteger e1.t (n1 / n2)); t= e1.t; loc= Util.Loc.merge e1.loc e2.loc}
      | OpMod when n1 >= 0 && n2 > 0 ->
          Some {e= EInt (n1 mod n2); t= e1.t; loc= Util.Loc.merge e1.loc e2.loc}
      | OpLsh when n2 >= 0 && n2 < 32 ->
          Some
            { e= EInt (fitInteger e1.t (Int32.to_int (Int32.shift_left (Int32.of_int n1) n2)))
            ; t= e1.t
            ; loc= Util.Loc.merge e1.loc e2.loc }
      | OpRsh when n2 >= 0 && n2 < 32 ->
          Some {e= EInt (n1 asr n2); t= e1.t; loc= Util.Loc.merge e1.loc e2.loc}
      | OpBand ->
          Some {e= EInt (n1 land n2); t= e1.t; loc= Util.Loc.merge e1.loc e2.loc}
      | OpBor ->
          Some {e= EInt (n1 lor n2); t= e1.t; loc= Util.Loc.merge e1.loc e2.loc}
      | OpBxor ->
          Some {e= EInt (n1 lxor n2); t= e1.t; loc= Util.Loc.merge e1.loc e2.loc}
      | OpEq ->
          Some {e= EBool (n1 = n2); t; loc= Util.Loc.merge e1.loc e2.loc}
      | OpNe ->
          Some {e= EBool (n1 <> n2); t; loc= Util.Loc.merge e1.loc e2.loc}
      | OpLe ->
          Some {e= EBool (n1 <= n2); t; loc= Util.Loc.merge e1.loc e2.loc}
      | OpLt ->
          Some {e= EBool (n1 < n2); t; loc= Util.Loc.merge e1.loc e2.loc}
      | OpGe ->
          Some {e= EBool (n1 >= n2); t; loc= Util.Loc.merge e1.loc e2.loc}
      | OpGt ->
          Some {e= EBool (n1 > n2); t; loc= Util.Loc.merge e1.loc e2.loc}
      | _ ->
          None )
    | ({e= EReal 0.0 | EFixed 0.0 | EInt 0; _} as zero), e | e, ({e= EReal 0.0 | EFixed 0.0 | EInt 0; _} as zero) -> (
      match op with OpAdd -> Some e | OpMul when not (Canonize.hasEffects e) -> Some zero | _ -> None )
    | _ ->
        None

  (* Whether 'a op (b op c)' is always '(a op b) op c' *)
  let isAssociative (op : operator) (t : type_) : bool =
    match (op, t.t) with
    | (OpAdd | OpMul), TInt16 ->
        false
    | (OpAdd | OpMul | OpBand | OpBor | OpBxor | OpLand | OpLor), _ ->
        true
    | (OpSub | OpDiv | OpMod | OpLsh | OpRsh | OpEq | OpNe | OpLt | OpLe | OpGt | OpGe), _ ->
        false

  (* Whether a literal made by regrouping others has a value in the generated code *)
  let isRepresentable (env : env) (e : exp) : bool =
    match (e.e, env.args.real) with
    | EFixed n, _ | EReal n, Fixed ->
        n >= -32768.0 && n < 32768.0
    | EReal n, Float ->
        n = 0.0 || (Float.abs n >= 1.1754944e-38 && Float.abs n <= 3.4028234e38)
    | _ ->
        true

  let evaluate (env : env) t op e1 e2 =
    let isInvalid (e : exp) =
      match (e.e, env.args.real) with
      | EReal v, Float ->
          Float.is_nan v
      | EReal v, Fixed | EFixed v, _ ->
          not (Float.is_finite v)
      | _ ->
          false
    in
    CCOption.filter (fun result -> not (isInvalid result)) (evaluate_op t op e1 e2)

  let exp =
    Mapper.make
    @@ fun env state (e : exp) ->
    let evaluate = evaluate env in
    let regroup t op e1 e2 = CCOption.filter (isRepresentable env) (evaluate t op e1 e2) in
    let fold (e : exp) =
      match e.e with
      | EOp (op, e1, e2) -> (
        match evaluate e.t op e1 e2 with Some e -> (reapply state, e) | None -> (state, e) )
      | _ ->
          (state, e)
    in
    match e with
    (* -(n) -> -n *)
    | {e= EUnOp (UOpNeg, ({e= EReal n; _} as e1)); _} ->
        (reapply state, {e1 with e= EReal (-.n)})
    | {e= EUnOp (UOpNeg, ({e= EFixed n; _} as e1)); _} ->
        (reapply state, {e1 with e= EFixed (-.n)})
    | {e= EUnOp (UOpNeg, ({e= EInt n; _} as e1)); _} ->
        (reapply state, {e1 with e= EInt (fitInteger e1.t (-n))})
    (* not (b) -> b' *)
    | {e= EUnOp (UOpNot, ({e= EBool b; _} as e1)); _} ->
        (reapply state, {e1 with e= EBool (not b)})
    (* e1 / e2 -> e1 * (1.0 / e2). The inverse of zero is not valid in fixed-point. *)
    | {e= EOp (OpDiv, e1, ({e= EReal n; _} as e2)); _} when n <> 0.0 || env.args.real = Float ->
        (reapply state, {e with e= EOp (OpMul, e1, {e2 with e= EReal (1.0 /. n)})})
    | {e= EOp (OpDiv, e1, ({e= EFixed n; _} as e2)); _} when n <> 0.0 ->
        (reapply state, {e with e= EOp (OpMul, e1, {e2 with e= EFixed (1.0 /. n)})})
    (* k1 * (k2 + e) -> k1 * k2 + k1 * e *)
    | { e=
          EOp
            ( OpMul
            , ({e= EReal _ | EInt _ | EFixed _; loc= loc1; _} as k1)
            , {e= EOp (OpAdd, ({e= EReal _ | EInt _ | EFixed _; _} as k2), e2); loc= loc2; _} )
      ; t= {t= TInt | TReal | TFix16; _}
      ; _ } -> (
      match regroup k1.t OpMul k1 k2 with
      | Some product ->
          let loc = Util.Loc.merge loc1 loc2 in
          (reapply state, {e with e= EOp (OpAdd, product, {e= EOp (OpMul, k1, e2); loc; t= k1.t})})
      | None ->
          fold e )
    | {e= EOp (op1, e1, {e= EOp (op2, e2, e3); _}); _} when op1 = op2 && isAssociative op1 e.t -> (
      match regroup e.t op1 e1 e2 with Some en -> (reapply state, {e with e= EOp (op1, en, e3)}) | None -> (state, e) )
    | _ ->
        fold e

  (* A bind that stores a value where it already is, or discards one that costs
     nothing. Indexed locations are excluded: an index can have effects. *)
  let redundant_bind (lhs : lexp) rhs =
    match (lhs.l, Path.exp_of_lexp lhs) with
    | LWild, _ ->
        discardable_value rhs
    | _, Some location ->
        Compare.exp location rhs = 0
    | _, None ->
        false

  let isDiscardableCall (e : exp) = match e.e with ECall {path; _} -> Builtin.is_discardable_name path | _ -> true

  (* The calls that remain when the value of an expression is not used *)
  let rec discard (e : exp) : stmt list =
    let loc = e.loc in
    let block e = C.sblock ~loc (discard e) in
    if not (Canonize.hasEffects e) then []
    else
      match e.e with
      | ECall _ when not (isDiscardableCall e) ->
          [C.sbind_wild ~loc e]
      | ECall {args= elems; _} | EArray elems | ETuple elems ->
          CCList.flat_map discard elems
      | EUnOp (_, e) | EMember (e, _) | ETMember (e, _) ->
          discard e
      | EOp (OpLand, e1, e2) when Canonize.hasEffects e2 ->
          [C.sif ~loc e1 (block e2) None]
      | EOp (OpLor, e1, e2) when Canonize.hasEffects e2 ->
          [C.sif ~loc (negate_condition e1) (block e2) None]
      | EOp (_, e1, e2) | EIndex {e= e1; index= e2} ->
          discard e1 @ discard e2
      | EIf {cond; then_; else_} when Canonize.hasEffects then_ || Canonize.hasEffects else_ ->
          [C.sif ~loc cond (block then_) (Some (block else_))]
      | EIf {cond; _} ->
          discard cond
      | ERecord {elems; _} ->
          CCList.flat_map (fun (_, e) -> discard e) elems
      | EUnit | EEmptyValue | EBool _ | EInt _ | EReal _ | EFixed _ | EString _ | EId _ ->
          []

  let stmt =
    Mapper.makeExpander
    @@ fun _env state (s : stmt) ->
    match s with
    | {s= StmtBind (lhs, rhs); _} when redundant_bind lhs rhs ->
        (state, [])
    | {s= StmtBind ({l= LWild; _}, rhs); _} when isDiscardableCall rhs ->
        (reapply state, discard rhs)
    (* removes else {} *)
    | {s= StmtIf (cond, then_, Some {s= StmtBlock []; _}); _} ->
        (state, [{s with s= StmtIf (cond, then_, None)}])
    (* An empty then-branch is not valid in all target languages. Invert the
       condition and keep the non-empty branch as the then-branch. *)
    | {s= StmtIf (cond, {s= StmtBlock []; _}, Some else_); _} ->
        let cond = negate_condition cond in
        (reapply state, [{s with s= StmtIf (cond, else_, None)}])
    (* removes if (cond) {} *)
    | {s= StmtIf (cond, {s= StmtBlock []; _}, None); _} ->
        (reapply state, discard cond)
    | _ ->
        (state, [s])

  let mapper = {Mapper.identity with exp; stmt}
end

(* Rewrites [int(floor(e))] into [int(e)] when [e] cannot be negative. A plain
   traversal, because a Mapper's linear state cannot join branches or loops. *)
module NonnegativeFloor = struct
  let literal_nonnegative (e : exp) = match e.e with EInt n -> n >= 0 | EReal n | EFixed n -> n >= 0.0 | _ -> false

  let rec is_nonnegative known (e : exp) =
    match e.e with
    | EInt n ->
        n >= 0
    | EReal n | EFixed n ->
        n >= 0.0
    | EId name ->
        Set.mem name known
    | EOp (OpAdd, lhs, rhs) | EOp (OpMul, lhs, rhs) ->
        is_nonnegative known lhs && is_nonnegative known rhs
    | ECall {path; args} -> (
      match (Builtin.of_name path, args) with
      | Some (Abs | Sqrt), [_] ->
          true
      | Some Clip, [_; lower; _] ->
          literal_nonnegative lower
      | Some (Real | Fix16 | Int | Floor), [arg] ->
          is_nonnegative known arg
      | _ ->
          false )
    | _ ->
        false

  let assigned_lexp assigned (l : lexp) =
    let rec loop assigned (l : lexp) =
      match l.l with
      | LId name ->
          Set.add name assigned
      | LTuple elems ->
          CCList.fold_left loop assigned elems
      | LWild | LMember _ | LIndex _ ->
          assigned
    in
    loop assigned l

  (* Every name a statement or anything nested in it may write. *)
  let assigned_stmt assigned s =
    fold_stmt
      (fun assigned (s : stmt) -> match s.s with StmtBind (lhs, _) -> assigned_lexp assigned lhs | _ -> assigned)
      assigned s

  let mapper =
    let exp =
      Mapper.make
      @@ fun _env state (e : exp) ->
      match e.e with
      | ECall {path; args= [({e= ECall {path= inner; args= [arg]}; t= {t= TReal | TFix16; _}; _} : exp)]} -> (
        match (Builtin.of_name path, Builtin.of_name inner) with
        | Some Int, Some Floor when is_nonnegative (Mapper.getData state) arg ->
            (state, {e with e= ECall {path; args= [arg]}})
        | _ ->
            (state, e) )
      | _ ->
          (state, e)
    in
    {Mapper.identity with exp}

  let rewrite_exp known e = snd (Mapper.exp mapper () (Mapper.defaultState known) e)

  (* Returns the rewritten statement and the facts holding after it. Branches
     and loops drop every name they may write, so no fact outlives its scope. *)
  let rec rewrite_stmt known (s : stmt) =
    match s.s with
    | StmtDecl (({d= DId (name, _); _} as decl), Some rhs) ->
        let rhs = rewrite_exp known rhs in
        let known = if is_nonnegative known rhs then Set.add name known else Set.remove name known in
        (known, {s with s= StmtDecl (decl, Some rhs)})
    | StmtDecl ({d= DId (name, _); _}, None) ->
        (Set.remove name known, s)
    | StmtBind (({l= LId name; _} as lhs), rhs) ->
        let rhs = rewrite_exp known rhs in
        let known = if is_nonnegative known rhs then Set.add name known else Set.remove name known in
        (known, {s with s= StmtBind (lhs, rhs)})
    | StmtBind (lhs, rhs) ->
        (known, {s with s= StmtBind (lhs, rewrite_exp known rhs)})
    | StmtReturn e ->
        (known, {s with s= StmtReturn (rewrite_exp known e)})
    | StmtBlock stmts ->
        let known, stmts =
          CCList.fold_left
            (fun (known, result) stmt ->
              let known, stmt = rewrite_stmt known stmt in
              (known, stmt :: result) )
            (known, []) stmts
        in
        (known, {s with s= StmtBlock (CCList.rev stmts)})
    | StmtIf (cond, then_, else_) ->
        let cond = rewrite_exp known cond in
        let _, then_ = rewrite_stmt known then_ in
        let else_ = Option.map (fun else_ -> snd (rewrite_stmt known else_)) else_ in
        (Set.diff known (assigned_stmt Set.empty s), {s with s= StmtIf (cond, then_, else_)})
    | StmtWhile (cond, body) ->
        let known = Set.diff known (assigned_stmt Set.empty s) in
        let cond = rewrite_exp known cond in
        let _, body = rewrite_stmt known body in
        (known, {s with s= StmtWhile (cond, body)})
    | StmtSwitch (cond, cases, default) ->
        let cond = rewrite_exp known cond in
        let cases = CCList.map (fun (case, body) -> (case, snd (rewrite_stmt known body))) cases in
        let default = Option.map (fun body -> snd (rewrite_stmt known body)) default in
        (Set.diff known (assigned_stmt Set.empty s), {s with s= StmtSwitch (cond, cases, default)})

  let run prog =
    CCList.map
      (fun (top : top_stmt) ->
        match top.top with
        | TopFunction (def, body) ->
            {top with top= TopFunction (def, snd (rewrite_stmt Set.empty body))}
        | _ ->
            top )
      prog
end

(* Replaces [i = (i + 1) % n] with an increment plus a range check, so the
   common case costs a comparison instead of an integer division. *)
module CircularBuffers = struct
  (* Below this, the branchy form is not worth it: small wraps are usually
     powers of two that StrengthReduction already turns into a mask. *)
  let minimum_modulus = 16

  let increment_modulo (e : exp) =
    let increment_base (increment : exp) =
      match increment.e with
      | EOp (OpAdd, {e= EInt 1; _}, base) | EOp (OpAdd, base, {e= EInt 1; _}) ->
          Some base
      | _ ->
          None
    in
    match e with
    | {e= EOp (OpMod, increment, ({e= EInt modulus; _} as modulus_exp)); t= {t= TInt; _}; _}
      when modulus > minimum_modulus ->
        Option.map (fun base -> (increment, base, modulus, modulus_exp)) (increment_base increment)
    | _ ->
        None

  let comparison loc op lhs rhs = {e= EOp (op, lhs, rhs); t= {C.bool_t with loc}; loc}

  (* [value] is already incremented; (-modulus, modulus) needs no repair, which
     matches truncated [%] and so aligns Lua and Python with the interpreter. *)
  let range_guard loc lhs value modulus modulus_exp =
    let zero = C.eint ~loc 0 in
    let negative_modulus = {modulus_exp with e= EInt (-modulus)} in
    let modulo = {value with e= EOp (OpMod, value, modulus_exp)} in
    let bind rhs = {s= StmtBind (lhs, rhs); loc} in
    let at_upper = comparison loc OpEq value modulus_exp in
    let upper_repair = {s= StmtIf (at_upper, bind zero, Some (bind modulo)); loc} in
    let below_lower = comparison loc OpLe value negative_modulus in
    let lower_repair = {s= StmtIf (below_lower, bind modulo, None); loc} in
    let above_upper = comparison loc OpGe value modulus_exp in
    {s= StmtIf (above_upper, upper_repair, Some lower_repair); loc}

  let lower_index env state loc index =
    match increment_modulo index with
    | None ->
        (state, None)
    | Some (increment, _, modulus, modulus_exp) ->
        let state, tick = getTick env state in
        let name = "_wrap_temp_" ^ string_of_int tick in
        let temp_lhs = {l= LId name; t= index.t; loc} in
        let temp_value = {e= EId name; t= index.t; loc} in
        let decl = {s= StmtDecl ({d= DId (name, None); t= index.t; loc}, None); loc} in
        let initialize = {s= StmtBind (temp_lhs, increment); loc} in
        let guard = range_guard loc temp_lhs temp_value modulus modulus_exp in
        (state, Some ([decl; initialize; guard], temp_value))

  let stmt =
    Mapper.makeExpander
    @@ fun env state (s : stmt) ->
    match s.s with
    | StmtBind (lhs, rhs) -> (
      match (Path.exp_of_lexp lhs, increment_modulo rhs) with
      | Some lhs_value, Some (increment, base, modulus, modulus_exp) when Compare.exp lhs_value base = 0 ->
          let initialize = {s= StmtBind (lhs, increment); loc= s.loc} in
          let guard = range_guard s.loc lhs lhs_value modulus modulus_exp in
          (reapply state, [initialize; guard])
      | _ -> (
        match rhs.e with
        | EIndex {e; index} -> (
          match lower_index env state s.loc index with
          | state, Some (prefix, index) ->
              (reapply state, prefix @ [{s with s= StmtBind (lhs, {rhs with e= EIndex {e; index}})}])
          | state, None ->
              (state, [s]) )
        | _ ->
            (state, [s]) ) )
    | StmtDecl (decl, Some ({e= EIndex {e; index}; _} as rhs)) -> (
      match lower_index env state s.loc index with
      | state, Some (prefix, index) ->
          (reapply state, prefix @ [{s with s= StmtDecl (decl, Some {rhs with e= EIndex {e; index}})}])
      | state, None ->
          (state, [s]) )
    | StmtReturn ({e= EIndex {e; index}; _} as rhs) -> (
      match lower_index env state s.loc index with
      | state, Some (prefix, index) ->
          (reapply state, prefix @ [{s with s= StmtReturn {rhs with e= EIndex {e; index}}}])
      | state, None ->
          (state, [s]) )
    | _ ->
        (state, [s])

  let mapper = {Mapper.identity with stmt}
end

module StrengthReduction = struct
  (* Helper functions to check if a number is a power of 2 *)
  let is_power_of_two n = n > 0 && n land (n - 1) = 0

  let log2 n =
    let rec loop acc x = if x = 1 then acc else loop (acc + 1) (x lsr 1) in
    loop 0 n

  (* Rules that drop or duplicate a matched subexpression require it to be a simple value:
     removing or repeating a function call would change how many times its side effects run. *)
  let isSimpleValue = IfExpressions.isSimpleValue

  (* Whether the rules would remove an operand that calls a function with effects *)
  let dropsEffects (e : exp) =
    let isZero (e : exp) = match e.e with EInt 0 | EReal 0.0 | EFixed 0.0 -> true | _ -> false in
    match e.e with
    | EOp ((OpMul | OpBand), dropped, zero) when isZero zero ->
        Canonize.hasEffects dropped
    | EOp ((OpMul | OpBand | OpDiv), zero, dropped) when isZero zero ->
        Canonize.hasEffects dropped
    | EOp (OpMod, dropped, {e= EInt 1; _})
    | EOp (OpLand, dropped, {e= EBool false; _})
    | EOp (OpLor, dropped, {e= EBool true; _}) ->
        Canonize.hasEffects dropped
    | _ ->
        false

  (* Main strength reduction for expressions *)
  let exp =
    Mapper.make
    @@ fun _env state e ->
    match e with
    | e when dropsEffects e ->
        (state, e) (* ========== INTEGER ARITHMETIC OPTIMIZATIONS ========== *)
    (* x * 0 -> 0, x * 1 -> x (extend existing patterns) *)
    | {e= EOp (OpMul, _, {e= EInt 0; _}); _} | {e= EOp (OpMul, {e= EInt 0; _}, _); _} ->
        (reapply state, {e with e= EInt 0})
    | {e= EOp (OpMul, e1, {e= EInt 1; _}); _} ->
        (reapply state, e1)
    | {e= EOp (OpMul, {e= EInt 1; _}, e2); _} ->
        (reapply state, e2)
    (* x * 2^n -> x << n (for integer types) *)
    | {e= EOp (OpMul, e1, {e= EInt n; _}); t= {t= TInt; _}; loc} when is_power_of_two n ->
        let shift_amount = log2 n in
        (reapply state, {e= EOp (OpLsh, e1, C.eint ~loc shift_amount); t= e.t; loc})
    | {e= EOp (OpMul, {e= EInt n; _}, e2); t= {t= TInt; _}; loc} when is_power_of_two n ->
        let shift_amount = log2 n in
        (reapply state, {e= EOp (OpLsh, e2, C.eint ~loc shift_amount); t= e.t; loc})
    (* x / 2^n is not x >> n: the division rounds towards zero and the shift rounds down *)
    (* Removed x + x -> x * 2 transformation as it causes issues with constant propagation *)
    (* x * -1 -> -x *)
    | {e= EOp (OpMul, e1, {e= EInt -1; _}); _} ->
        (reapply state, {e with e= EUnOp (UOpNeg, e1)})
    | {e= EOp (OpMul, {e= EInt -1; _}, e2); _} ->
        (reapply state, {e with e= EUnOp (UOpNeg, e2)})
    (* x % 1 -> 0 *)
    | {e= EOp (OpMod, _, {e= EInt 1; _}); _} ->
        (reapply state, {e with e= EInt 0})
    (* NOTE: x % 2^n -> x & (2^n - 1) optimization removed because Lua 5.1/LuaJIT
       doesn't support native bitwise operators, and modulo works correctly *)
    (* 0 / x -> 0 *)
    | {e= EOp (OpDiv, {e= EInt 0; _}, _); _} ->
        (reapply state, {e with e= EInt 0})
    (* ========== FLOATING POINT ARITHMETIC OPTIMIZATIONS ========== *)
    (* x * 0.0 -> 0.0, x * 1.0 -> x *)
    | {e= EOp (OpMul, _, {e= EReal 0.0; _}); _} | {e= EOp (OpMul, {e= EReal 0.0; _}, _); _} ->
        (reapply state, {e with e= EReal 0.0})
    | {e= EOp (OpMul, e1, {e= EReal 1.0; _}); _} ->
        (reapply state, e1)
    | {e= EOp (OpMul, {e= EReal 1.0; _}, e2); _} ->
        (reapply state, e2)
    (* x * -1.0 -> -x *)
    | {e= EOp (OpMul, e1, {e= EReal -1.0; _}); _} ->
        (reapply state, {e with e= EUnOp (UOpNeg, e1)})
    | {e= EOp (OpMul, {e= EReal -1.0; _}, e2); _} ->
        (reapply state, {e with e= EUnOp (UOpNeg, e2)})
    (* 0.0 / x -> 0.0 *)
    | {e= EOp (OpDiv, {e= EReal 0.0; _}, _); loc; _} ->
        (reapply state, C.ereal ~loc 0.0)
    (* Removed x * 2.0 -> x + x transformation as it interferes with constant folding *)
    (* Removed x * 0.5 <-> x / 2.0 transformations as they create cycles with other passes *)
    (* Removed problematic power-of-2 real multiplication transformation *)
    (* ========== FIXED POINT ARITHMETIC OPTIMIZATIONS ========== *)
    (* Similar patterns for fixed point (TFix16) *)
    | {e= EOp (OpMul, _, {e= EFixed 0.0; _}); _} | {e= EOp (OpMul, {e= EFixed 0.0; _}, _); _} ->
        (reapply state, {e with e= EFixed 0.0})
    | {e= EOp (OpMul, e1, {e= EFixed 1.0; _}); _} ->
        (reapply state, e1)
    | {e= EOp (OpMul, {e= EFixed 1.0; _}, e2); _} ->
        (reapply state, e2 (* Removed x * 2.0 -> x + x for fixed point as it interferes with constant folding *))
    (* x * -1.0 -> -x (fixed) *)
    | {e= EOp (OpMul, e1, {e= EFixed -1.0; _}); _} ->
        (reapply state, {e with e= EUnOp (UOpNeg, e1)})
    | {e= EOp (OpMul, {e= EFixed -1.0; _}, e2); _} ->
        (reapply state, {e with e= EUnOp (UOpNeg, e2)})
    (* 0.0 / x -> 0.0 (fixed) *)
    | {e= EOp (OpDiv, {e= EFixed 0.0; _}, _); loc; _} ->
        (reapply state, C.efix16 ~loc 0.0)
    (* ========== DIVISION BY 1 OPTIMIZATIONS ========== *)
    (* x / 1 -> x (for all numeric types) *)
    | {e= EOp (OpDiv, e1, {e= EInt 1; _}); _} ->
        (reapply state, e1)
    | {e= EOp (OpDiv, e1, {e= EReal 1.0; _}); _} ->
        (reapply state, e1)
    | {e= EOp (OpDiv, e1, {e= EFixed 1.0; _}); _} ->
        (reapply state, e1)
    (* ========== FUNCTION CALL OPTIMIZATIONS ========== *)
    (* pow(x, 2) -> x * x *)
    | {e= ECall {path= "pow"; args= [x; {e= EReal 2.0; _}]}; _} when isSimpleValue x ->
        (reapply state, {e with e= EOp (OpMul, x, x)})
    | {e= ECall {path= "pow"; args= [x; {e= EInt 2; _}]}; _} when isSimpleValue x ->
        (reapply state, {e with e= EOp (OpMul, x, x)})
    | {e= ECall {path= "pow"; args= [x; {e= EFixed 2.0; _}]}; _} when isSimpleValue x ->
        (reapply state, {e with e= EOp (OpMul, x, x)})
    (* pow(x, 3) -> x * x * x *)
    | {e= ECall {path= "pow"; args= [x; {e= EReal 3.0; _}]}; _} when isSimpleValue x ->
        let x_squared = {e with e= EOp (OpMul, x, x)} in
        (reapply state, {e with e= EOp (OpMul, x, x_squared)})
    | {e= ECall {path= "pow"; args= [x; {e= EInt 3; _}]}; _} when isSimpleValue x ->
        let x_squared = {e with e= EOp (OpMul, x, x)} in
        (reapply state, {e with e= EOp (OpMul, x, x_squared)})
    (* pow(x, 4) -> (x * x) * (x * x) *)
    | {e= ECall {path= "pow"; args= [x; {e= EReal 4.0; _}]}; _} when isSimpleValue x ->
        let x_squared = {e with e= EOp (OpMul, x, x)} in
        (reapply state, {e with e= EOp (OpMul, x_squared, x_squared)})
    | {e= ECall {path= "pow"; args= [x; {e= EInt 4; _}]}; _} when isSimpleValue x ->
        let x_squared = {e with e= EOp (OpMul, x, x)} in
        (reapply state, {e with e= EOp (OpMul, x_squared, x_squared)})
    (* pow(x, 0.5) -> sqrt(x) *)
    | {e= ECall {path= "pow"; args= [x; {e= EReal 0.5; _}]}; _} ->
        (reapply state, {e with e= ECall {path= "sqrt"; args= [x]}})
    (* pow(x, -1) -> 1.0 / x *)
    | {e= ECall {path= "pow"; args= [x; {e= EReal -1.0; _}]}; loc; _} ->
        (reapply state, {e with e= EOp (OpDiv, C.ereal ~loc 1.0, x)})
    | {e= ECall {path= "pow"; args= [x; {e= EInt -1; _}]}; loc; _} ->
        (reapply state, {e with e= EOp (OpDiv, C.ereal ~loc 1.0, x)})
    (* pow(x, -2) -> 1.0 / (x * x) *)
    | {e= ECall {path= "pow"; args= [x; {e= EReal -2.0; _}]}; loc; _} when isSimpleValue x ->
        let x_squared = {e with e= EOp (OpMul, x, x)} in
        (reapply state, {e with e= EOp (OpDiv, C.ereal ~loc 1.0, x_squared)})
    | {e= ECall {path= "pow"; args= [x; {e= EInt -2; _}]}; loc; _} when isSimpleValue x ->
        let x_squared = {e with e= EOp (OpMul, x, x)} in
        (reapply state, {e with e= EOp (OpDiv, C.ereal ~loc 1.0, x_squared)})
    (* pow(x, 1) -> x *)
    | {e= ECall {path= "pow"; args= [x; {e= EReal 1.0; _}]}; _} ->
        (reapply state, x)
    | {e= ECall {path= "pow"; args= [x; {e= EInt 1; _}]}; _} ->
        (reapply state, x)
    | {e= ECall {path= "pow"; args= [x; {e= EFixed 1.0; _}]}; _} ->
        (reapply state, x)
    (* pow(x, 0) -> 1 *)
    | {e= ECall {path= "pow"; args= [x; {e= EReal 0.0; _}]}; loc; _} when isSimpleValue x ->
        (reapply state, C.ereal ~loc 1.0)
    | {e= ECall {path= "pow"; args= [x; {e= EInt 0; _}]}; loc; _} when isSimpleValue x ->
        (reapply state, C.eint ~loc 1)
    | {e= ECall {path= "pow"; args= [x; {e= EFixed 0.0; _}]}; loc; _} when isSimpleValue x ->
        (reapply state, C.efix16 ~loc 1.0 (* ========== MATHEMATICAL IDENTITIES ========== *))
    (* abs(abs(x)) -> abs(x) *)
    | {e= ECall {path= "abs"; args= [{e= ECall {path= "abs"; args= [x]}; _}]}; _} ->
        (reapply state, {e with e= ECall {path= "abs"; args= [x]}})
    (* sqrt(x * x) -> abs(x) (mathematically correct) *)
    | {e= ECall {path= "sqrt"; args= [{e= EOp (OpMul, x1, x2); _}]}; _} when Compare.exp x1 x2 = 0 && isSimpleValue x1
      ->
        (reapply state, {e with e= ECall {path= "abs"; args= [x1]}})
    (* Removed log(exp(x)) <-> exp(log(x)) transformations as they may create cycles *)
    (* Removed sin/cos constant optimizations as they conflict with existing Builtin pass *)

    (* ========== BITWISE OPERATIONS OPTIMIZATIONS ========== *)
    (* x & 0 -> 0 *)
    | {e= EOp (OpBand, _, {e= EInt 0; _}); _} | {e= EOp (OpBand, {e= EInt 0; _}, _); _} ->
        (reapply state, {e with e= EInt 0})
    (* x | 0 -> x *)
    | {e= EOp (OpBor, e1, {e= EInt 0; _}); _} ->
        (reapply state, e1)
    | {e= EOp (OpBor, {e= EInt 0; _}, e2); _} ->
        (reapply state, e2)
    (* x ^ 0 -> x *)
    | {e= EOp (OpBxor, e1, {e= EInt 0; _}); _} ->
        (reapply state, e1)
    | {e= EOp (OpBxor, {e= EInt 0; _}, e2); _} ->
        (reapply state, e2)
    (* x ^ x -> 0 *)
    | {e= EOp (OpBxor, e1, e2); _} when Compare.exp e1 e2 = 0 && isSimpleValue e1 ->
        (reapply state, {e with e= EInt 0})
    (* x << 0 -> x, x >> 0 -> x *)
    | {e= EOp (OpLsh, e1, {e= EInt 0; _}); _} ->
        (reapply state, e1)
    | {e= EOp (OpRsh, e1, {e= EInt 0; _}); _} ->
        (reapply state, e1)
    (* x & x -> x, x | x -> x *)
    | {e= EOp (OpBand, e1, e2); _} when Compare.exp e1 e2 = 0 && isSimpleValue e1 ->
        (reapply state, e1)
    | {e= EOp (OpBor, e1, e2); _} when Compare.exp e1 e2 = 0 && isSimpleValue e1 ->
        (reapply state, e1)
    (* x & -1 -> x (all bits set) *)
    | {e= EOp (OpBand, e1, {e= EInt -1; _}); _} ->
        (reapply state, e1)
    | {e= EOp (OpBand, {e= EInt -1; _}, e2); _} ->
        (reapply state, e2)
    (* ========== NEGATION OPTIMIZATIONS ========== *)
    (* -(-x) -> x. The first negation of an int16 can saturate. *)
    | {e= EUnOp (UOpNeg, {e= EUnOp (UOpNeg, x); _}); t= {t= TInt | TReal | TFix16; _}; _} ->
        (reapply state, x)
    (* not(not(x)) -> x *)
    | {e= EUnOp (UOpNot, {e= EUnOp (UOpNot, x); _}); _} ->
        (reapply state, x)
    (* ========== BOOLEAN LOGIC OPTIMIZATIONS ========== *)
    (* x && true -> x *)
    | {e= EOp (OpLand, e1, {e= EBool true; _}); _} ->
        (reapply state, e1)
    | {e= EOp (OpLand, {e= EBool true; _}, e2); _} ->
        (reapply state, e2)
    (* x && false -> false *)
    | {e= EOp (OpLand, _, {e= EBool false; loc; _}); _} ->
        (reapply state, C.ebool ~loc false)
    | {e= EOp (OpLand, {e= EBool false; loc; _}, _); _} ->
        (reapply state, C.ebool ~loc false)
    (* x || false -> x *)
    | {e= EOp (OpLor, e1, {e= EBool false; _}); _} ->
        (reapply state, e1)
    | {e= EOp (OpLor, {e= EBool false; _}, e2); _} ->
        (reapply state, e2)
    (* x || true -> true *)
    | {e= EOp (OpLor, _, {e= EBool true; loc; _}); _} ->
        (reapply state, C.ebool ~loc true)
    | {e= EOp (OpLor, {e= EBool true; loc; _}, _); _} ->
        (reapply state, C.ebool ~loc true)
    (* ========== COMPARISON SELF-IDENTITIES ========== *)
    (* x == x -> true (int only, floats have NaN) *)
    | {e= EOp (OpEq, e1, e2); loc; _} when Compare.exp e1 e2 = 0 && e1.t.t = TInt && isSimpleValue e1 ->
        (reapply state, C.ebool ~loc true)
    (* x != x -> false (int only) *)
    | {e= EOp (OpNe, e1, e2); loc; _} when Compare.exp e1 e2 = 0 && e1.t.t = TInt && isSimpleValue e1 ->
        (reapply state, C.ebool ~loc false)
    (* x < x -> false, x > x -> false *)
    | {e= EOp (OpLt, e1, e2); loc; _} when Compare.exp e1 e2 = 0 && isSimpleValue e1 ->
        (reapply state, C.ebool ~loc false)
    | {e= EOp (OpGt, e1, e2); loc; _} when Compare.exp e1 e2 = 0 && isSimpleValue e1 ->
        (reapply state, C.ebool ~loc false)
    (* x <= x -> true, x >= x -> true (int only) *)
    | {e= EOp (OpLe, e1, e2); loc; _} when Compare.exp e1 e2 = 0 && e1.t.t = TInt && isSimpleValue e1 ->
        (reapply state, C.ebool ~loc true)
    | {e= EOp (OpGe, e1, e2); loc; _} when Compare.exp e1 e2 = 0 && e1.t.t = TInt && isSimpleValue e1 ->
        (reapply state, C.ebool ~loc true)
    (* ========== MIN/MAX OPTIMIZATIONS ========== *)
    (* min(x, x) -> x, max(x, x) -> x *)
    | {e= ECall {path= "min"; args= [x1; x2]}; _} when Compare.exp x1 x2 = 0 && isSimpleValue x1 ->
        (reapply state, x1)
    | {e= ECall {path= "max"; args= [x1; x2]}; _} when Compare.exp x1 x2 = 0 && isSimpleValue x1 ->
        (reapply state, x1)
    (* No optimization found *)
    | _ ->
        (state, e)

  let mapper = {Mapper.identity with exp}
end

module Sort = struct
  let dependencies = Location.mapper |> Mapper.seq CollectDependencies.mapper

  let rec split types functions externals constants stmts =
    match stmts with
    | [] ->
        (CCList.rev types, CCList.rev functions, CCList.rev externals, CCList.rev constants)
    | ({top= TopType {path; _}; _} as h) :: t ->
        split ((path, h) :: types) functions externals constants t
    | ({top= TopAlias {path; _}; _} as h) :: t ->
        split ((path, h) :: types) functions externals constants t
    | ({top= TopFunction ({name; _}, _); _} as h) :: t ->
        split types ((name, h) :: functions) externals constants t
    | ({top= TopExternal _; _} as h) :: t ->
        split types functions (h :: externals) constants t
    | ({top= TopConstant _; _} as h) :: t ->
        split types functions externals (h :: constants) t

  let rec sort deps table visited sorted stmts =
    match stmts with
    | [] ->
        CCList.rev sorted
    | {top= TopType {path= name; _}; _} :: t
    | {top= TopAlias {path= name; _}; _} :: t
    | {top= TopFunction ({name; _}, _); _} :: t
    | {top= TopExternal ({name; _}, _); _} :: t
    | {top= TopConstant (name, _, _, _, _); _} :: t ->
        let visited, sorted = pullIn deps table visited sorted name in
        sort deps table visited sorted t

  and pullIn deps table visited sorted name =
    if Set.mem name visited then (visited, sorted)
    else
      match Map.find_opt name deps with
      | None -> (
          let visited = Set.add name visited in
          match Map.find_opt name table with Some stmt -> (visited, stmt :: sorted) | None -> (visited, sorted) )
      | Some dep_set ->
          let visited = Set.add name visited in
          let missing = Set.filter (fun name -> not (Set.mem name visited)) dep_set in
          let visited, sorted =
            Set.fold (fun name (visited, sorted) -> pullIn deps table visited sorted name) missing (visited, sorted)
          in
          let stmt = Map.find name table in
          (visited, stmt :: sorted)

  let getDependencies args prog =
    let state, _ = Mapper.prog dependencies (default_env args) (Mapper.defaultState (default_data ())) prog in
    let data = Mapper.getData state in
    (data.type_deps, data.function_deps)

  let run args prog =
    let type_deps, function_deps = getDependencies args prog in
    let types, functions, externals, constants = split [] [] [] [] prog in
    let type_table = Map.of_list types in
    let functions_table = Map.of_list functions in
    let types = sort type_deps type_table Set.empty [] (CCList.map snd types) in
    let functions = sort function_deps functions_table Set.empty [] (CCList.map snd functions) in
    types @ constants @ externals @ functions
end

module DeadCodeElimination = struct
  let nameOfTopStmt (s : top_stmt) : string =
    match s.top with
    | TopFunction ({name; _}, _) | TopExternal ({name; _}, _) ->
        name
    | TopType {path; _} | TopAlias {path; _} ->
        path
    | TopConstant (name, _, _, _, _) ->
        name

  let depsOfType = CollectDependencies.recordsOfType

  let rec depsOfExp (constants : Set.t) (acc : Set.t) (e : exp) : Set.t =
    let acc = depsOfType acc e.t in
    match e.e with
    | ECall {path; args} ->
        let acc = Set.add path acc in
        List.fold_left (depsOfExp constants) acc args
    | ERecord {path; elems} ->
        let acc = Set.add path acc in
        List.fold_left (fun acc (_, v) -> depsOfExp constants acc v) acc elems
    | EId name ->
        if Set.mem name constants then Set.add name acc else acc
    | EUnOp (_, e1) ->
        depsOfExp constants acc e1
    | EOp (_, e1, e2) ->
        let acc = depsOfExp constants acc e1 in
        depsOfExp constants acc e2
    | EIndex {e= e1; index} ->
        let acc = depsOfExp constants acc e1 in
        depsOfExp constants acc index
    | EArray elems ->
        List.fold_left (depsOfExp constants) acc elems
    | EIf {cond; then_; else_} ->
        let acc = depsOfExp constants acc cond in
        let acc = depsOfExp constants acc then_ in
        depsOfExp constants acc else_
    | ETuple elems ->
        List.fold_left (depsOfExp constants) acc elems
    | EMember (e1, _) | ETMember (e1, _) ->
        depsOfExp constants acc e1
    | EUnit | EEmptyValue | EBool _ | EInt _ | EReal _ | EFixed _ | EString _ ->
        acc

  let depsOfLexp (constants : Set.t) (acc : Set.t) (l : lexp) : Set.t =
    let rec aux (acc : Set.t) (l : lexp) : Set.t =
      let acc = depsOfType acc l.t in
      match l.l with
      | LWild | LId _ ->
          acc
      | LMember (l1, _) ->
          aux acc l1
      | LIndex {e= l1; index} ->
          let acc = aux acc l1 in
          depsOfExp constants acc index
      | LTuple ls ->
          List.fold_left aux acc ls
    in
    aux acc l

  let rec depsOfStmt (constants : Set.t) (acc : Set.t) (s : stmt) : Set.t =
    match s.s with
    | StmtDecl (d, init) -> (
        let acc = depsOfType acc d.t in
        match init with None -> acc | Some e -> depsOfExp constants acc e )
    | StmtBind (l, e) ->
        let acc = depsOfLexp constants acc l in
        depsOfExp constants acc e
    | StmtReturn e ->
        depsOfExp constants acc e
    | StmtBlock stmts ->
        List.fold_left (depsOfStmt constants) acc stmts
    | StmtIf (cond, then_, else_) -> (
        let acc = depsOfExp constants acc cond in
        let acc = depsOfStmt constants acc then_ in
        match else_ with None -> acc | Some s -> depsOfStmt constants acc s )
    | StmtWhile (cond, body) ->
        let acc = depsOfExp constants acc cond in
        depsOfStmt constants acc body
    | StmtSwitch (cond, cases, default) -> (
        let acc = depsOfExp constants acc cond in
        let acc =
          List.fold_left
            (fun acc (e, s) ->
              let acc = depsOfExp constants acc e in
              depsOfStmt constants acc s )
            acc cases
        in
        match default with None -> acc | Some s -> depsOfStmt constants acc s )

  let depsOfParams (acc : Set.t) (params : param list) : Set.t =
    List.fold_left (fun acc (p : param) -> depsOfType acc p.t) acc params

  let depsOfReturnType (acc : Set.t) (t : type_ list * type_) : Set.t =
    let acc = List.fold_left depsOfType acc (fst t) in
    depsOfType acc (snd t)

  let contextTypeOfFunction (def : function_def) : string option =
    match def.args with {t= {t= TStruct {path; _}; _}; _} :: _ -> Some path | _ -> None

  let addDep (graph : Set.t Map.t) (from_name : string) (to_name : string) : Set.t Map.t =
    let deps = match Map.find_opt from_name graph with None -> Set.empty | Some s -> s in
    Map.add from_name (Set.add to_name deps) graph

  let buildDependencyGraph (constants : Set.t) (prog : prog) : Set.t Map.t =
    let graph =
      List.fold_left
        (fun graph (s : top_stmt) ->
          let name = nameOfTopStmt s in
          let deps =
            match s.top with
            | TopFunction (def, body) ->
                let acc = depsOfParams Set.empty def.args in
                let acc = depsOfReturnType acc def.t in
                depsOfStmt constants acc body
            | TopExternal (def, _) ->
                let acc = depsOfParams Set.empty def.args in
                depsOfReturnType acc def.t
            | TopType {members; _} ->
                List.fold_left (fun acc (_, mt, _, _) -> depsOfType acc mt) Set.empty members
            | TopAlias {alias_of; _} ->
                Set.singleton alias_of
            | TopConstant (_, _, t, e, _) ->
                let acc = depsOfType Set.empty t in
                depsOfExp constants acc e
          in
          Map.add name deps graph )
        Map.empty prog
    in
    (* Reverse alias edges: when a base type is reachable, its aliases become reachable.
       This ensures that and-grouped functions sharing context types via aliases are preserved. *)
    let graph =
      List.fold_left
        (fun graph (s : top_stmt) ->
          match s.top with TopAlias {path; alias_of} -> addDep graph alias_of path | _ -> graph )
        graph prog
    in
    (* Reverse context-type edges: a reachable context type makes the functions
       taking it as their first parameter reachable too. *)
    let graph =
      List.fold_left
        (fun graph (s : top_stmt) ->
          match s.top with
          | TopFunction (def, _) | TopExternal (def, _) -> (
            match contextTypeOfFunction def with Some ctx_type -> addDep graph ctx_type def.name | None -> graph )
          | _ ->
              graph )
        graph prog
    in
    graph

  let findRoots (prog : prog) (all_names : Set.t) : Set.t =
    (* Phase 1: Collect context types of is_root functions *)
    let root_context_types =
      List.fold_left
        (fun acc (s : top_stmt) ->
          match s.top with
          | TopFunction (def, _) when def.info.is_root -> (
            match contextTypeOfFunction def with Some path -> Set.add path acc | None -> acc )
          | _ ->
              acc )
        Set.empty prog
    in
    (* Phase 2: Mark roots *)
    List.fold_left
      (fun roots (s : top_stmt) ->
        match s.top with
        (* All is_root functions *)
        | TopFunction (def, _) when def.info.is_root ->
            Set.add def.name roots
        | TopExternal (def, _) when def.info.is_root ->
            Set.add def.name roots
        (* Functions whose first param is a root context type *)
        | TopFunction (def, _) | TopExternal (def, _) -> (
          match contextTypeOfFunction def with
          | Some path when Set.mem path root_context_types ->
              Set.add def.name roots
          | _ ->
              roots )
        (* Root context types themselves *)
        | TopType {path; _} when Set.mem path root_context_types ->
            (* Also add _init and _alloc companions if they exist *)
            let roots = Set.add path roots in
            let init_name = path ^ "_init" in
            let alloc_name = path ^ "_alloc" in
            let roots = if Set.mem init_name all_names then Set.add init_name roots else roots in
            if Set.mem alloc_name all_names then Set.add alloc_name roots else roots
        | TopAlias {path; _} when Set.mem path root_context_types ->
            Set.add path roots
        | _ ->
            roots )
      Set.empty prog

  let reachable (graph : Set.t Map.t) (roots : Set.t) : Set.t =
    let rec dfs (visited : Set.t) (name : string) : Set.t =
      if Set.mem name visited then visited
      else
        let visited = Set.add name visited in
        match Map.find_opt name graph with
        | None ->
            visited
        | Some deps ->
            Set.fold (fun dep visited -> dfs visited dep) deps visited
    in
    Set.fold (fun root visited -> dfs visited root) roots Set.empty

  let run (args : Util.Args.args) (prog : prog) : prog =
    match args.roots with
    | [] ->
        prog
    | _ ->
        let all_names = List.fold_left (fun acc s -> Set.add (nameOfTopStmt s) acc) Set.empty prog in
        let constants =
          List.fold_left
            (fun acc (s : top_stmt) -> match s.top with TopConstant (name, _, _, _, _) -> Set.add name acc | _ -> acc)
            Set.empty prog
        in
        let graph = buildDependencyGraph constants prog in
        let roots = findRoots prog all_names in
        let reachable_set = reachable graph roots in
        List.filter (fun s -> Set.mem (nameOfTopStmt s) reachable_set) prog
end

(* The rewrites that only make the code better, by the name used in the flag -skip-pass. The program has to
   give the same results without any of them. *)
let optional_rewrites =
  [ ("canonize", Canonize.mapper)
  ; ("constants", ConstantPropagation.mapper)
  ; ("strength", StrengthReduction.mapper)
  ; ("simplify", Simplify.mapper)
  ; ("builtins", FoldBuiltins.mapper)
  ; ("circular", CircularBuffers.mapper) ]

(* The rewrites that the generators and the interpreter need *)
let required_rewrites (real : Util.Args.real_format) =
  [IfExpressions.mapper; Tuples.mapper; Cast.mapper real; LiteralArrays.mapper; LiteralRecords.mapper]

let isSkipped (args : Util.Args.args) (name : string) : bool = CCList.mem ~eq:String.equal name args.skip_passes

let passes (args : Util.Args.args) =
  let optional = CCList.filter (fun (name, _) -> not (isSkipped args name)) optional_rewrites in
  let rewrites = (Markers.mapper :: CCList.map snd optional) @ required_rewrites args.real in
  CCList.fold_left (fun first next -> Mapper.seq next first) Location.mapper rewrites

(* Number of expressions in a top statement. Some rewrites simplify one nesting level per
   application, so the number of repetitions a statement needs grows with its size. *)
let countExpressions (s : top_stmt) : int =
  let count = ref 0 in
  let exp = Mapper.make (fun _env state e -> incr count ; (state, e)) in
  let _ = Mapper.top_stmt {Mapper.identity with exp} () (Mapper.defaultState ()) s in
  !count

(* The limit is taken from the statement before it is rewritten, since folding makes it smaller *)
let repeatLimit (prog : prog) : int = match prog with [] -> 0 | h :: _ -> 20 + countExpressions h

let rec apply passes env state prog n limit =
  if n > limit then
    let loc = match prog with h :: _ -> h.loc | [] -> Util.Loc.default in
    Util.Error.raiseError "Internal error: the optimization of this code did not converge." loc
  else
    match prog with
    | [] ->
        (state, [])
    | h :: t ->
        let state, h = Mapper.top_stmt passes env state h in
        let data = Mapper.getData state in
        if data.repeat then
          let data = {data with repeat= false} in
          let state, h = apply passes env (Mapper.setData state data) h (n + 1) limit in
          apply passes env state (h @ t) (n + 1) limit
        else
          let state, t = apply passes env state t 0 (repeatLimit t) in
          (state, h @ t)

let fix16ToReal (prog : prog) : prog = Fix16ToReal.run prog

let applyPasses args (prog : prog) : prog =
  snd (apply (passes args) (default_env args) (Mapper.defaultState (default_data ())) prog 0 (repeatLimit prog))

type necessity = Required | Optional

(* The stages of the optimization, in order. The flag -stop-after names the last one to run, and -skip-pass
   can remove the optional ones. *)
let stages (args : Util.Args.args) : (string * necessity * (prog -> prog)) list =
  [ ("apply1", Required, fun prog -> applyPasses args (Evaluation_order.run prog))
  ; ("floor", Optional, NonnegativeFloor.run)
  ; ("local", Optional, Local_optimization.run)
  ; ("apply2", Required, applyPasses args)
  ; ("sort", Required, Sort.run args)
  ; ("dce", Optional, DeadCodeElimination.run args)
  ; ("arguments", Required, Assigned_arguments.run args)
  ; ("copies", Required, Copies.run)
  ; ("const", Required, Constness.run) ]

let optional : string list =
  let optionalStage (name, necessity, _) = match necessity with Optional -> Some name | Required -> None in
  CCList.map fst optional_rewrites @ CCList.filter_map optionalStage (stages Util.Args.default_arguments)

let checkSkipped (args : Util.Args.args) : unit =
  match CCList.find_opt (fun name -> not (CCList.mem ~eq:String.equal name optional)) args.skip_passes with
  | None ->
      ()
  | Some name ->
      Util.Error.raiseErrorMsg
        (Printf.sprintf "The pass '%s' cannot be skipped. The valid options are: %s" name (String.concat ", " optional))

let run ?(observe = fun _ _ -> ()) (args : Util.Args.args) (prog : prog) : prog =
  let rec loop prog stages =
    match stages with
    | [] ->
        prog
    | (name, Optional, _) :: rest when isSkipped args name ->
        loop prog rest
    | (name, (Required | Optional), stage) :: rest ->
        let prog = stage prog in
        observe name prog ;
        if Option.equal String.equal args.stop_after (Some name) then prog else loop prog rest
  in
  checkSkipped args ;
  loop prog (stages args)
