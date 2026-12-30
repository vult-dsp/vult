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
open Core.Prog
open Core
open Util.Maps

type code = Core.Prog.top_stmt list

type env = {decl: (int option * type_) Map.t; dummy: int; code: Util.Args.code}

let default_env (args : Util.Args.args) : env = {decl= Map.empty; dummy= 0; code= args.code}

type context = {ext_names: string Map.t; args: Util.Args.args}

let getExtCall (context : context) name = match Map.find_opt name context.ext_names with Some name -> name | _ -> name

type decl = Nothing | Initialize of string * int option * type_ | Declare of string * int option * type_

let findRemove env n =
  match Map.find_opt n env.decl with
  | Some (dim, t) ->
      let decl = Map.remove n env.decl in
      ({env with decl}, Some (dim, t))
  | None ->
      (env, None)

let rec getInitRHS (code : Util.Args.code) (t : type_) : exp option =
  match t.t with
  | TVoid _ ->
      Some C.eunit
  | TInt ->
      Some (C.eint 0)
  | TInt16 ->
      Some (C.eint 0)
  | TReal ->
      Some (C.ereal 0.0)
  | TFix16 ->
      Some (C.efix16 0.0)
  | TString ->
      Some (C.estring "")
  | TBool ->
      Some (C.ebool false)
  | TArray (size, elem_t) ->
      CCOption.map (fun elem -> C.ecall "initializeArray" [elem; C.eint size] t) (getInitElement code elem_t)
  | _ ->
      None

(* The declaration of a record or a list creates it, but the one of an array does not create its elements in every
   language *)
and getInitElement (code : Util.Args.code) (t : type_) : exp option =
  match (t.t, code) with
  | TStruct {path; _}, (JSCode | LuaCode | PythonCode | JuliaCode) ->
      Some (C.ecall (path ^ "_alloc") [] t)
  | TList _, (JSCode | LuaCode | PythonCode | JuliaCode) ->
      Some {e= EEmptyValue; t; loc= t.loc}
  | (TStruct _ | TList _), (NoCode | CppCode | JavaCode | ZigCode) ->
      None
  | (TVoid _ | TInt | TInt16 | TReal | TFix16 | TString | TBool | TArray _ | TTuple _ | TEmptyType), _ ->
      getInitRHS code t

let generateInitializations env vars =
  let decl, env =
    CCList.fold_left
      (fun (acc, env) var ->
        match findRemove env var with env, None -> (acc, env) | env, Some (dim, t) -> ((var, dim, t) :: acc, env) )
      ([], env) vars
  in
  let stmts =
    CCList.fold_left (fun acc (n, size, t) -> C.sdecl_init ~size n (getInitRHS env.code t) t :: acc) [] decl
  in
  (env, stmts)

let getNecessaryDeclarations (env : env) (e : exp) =
  let vars = Core.Analysis.GetVariables.in_exp e in
  generateInitializations env (Set.to_list vars)

(* The declarations of the variables used by the indexes of an assignment *)
let rec getIndexDeclarations (env : env) (l : lexp) =
  match l.l with
  | LWild | LId _ ->
      (env, [])
  | LMember (l, _) ->
      getIndexDeclarations env l
  | LIndex {e; index} ->
      let env, base_stmts = getIndexDeclarations env e in
      let env, index_stmts = getNecessaryDeclarations env index in
      (env, base_stmts @ index_stmts)
  | LTuple elems ->
      CCList.fold_left
        (fun (env, stmts) l ->
          let env, new_stmts = getIndexDeclarations env l in
          (env, stmts @ new_stmts) )
        (env, []) elems

let getPendingDeclarations (env : env) =
  let stmts = Map.fold (fun n (size, t) acc -> C.sdecl_init ~size n (getInitRHS env.code t) t :: acc) env.decl [] in
  ({env with decl= Map.empty}, stmts)

let rec getLDecl (env : env) (l : lexp) =
  match l with
  | {l= LId n; _} -> (
    match findRemove env n with env, Some (dim, t) -> (env, Initialize (n, dim, t)) | env, None -> (env, Nothing) )
  | {l= LWild; _} ->
      (env, Nothing)
  | {l= LMember (l, _); _} -> (
    match getLDecl env l with env, Initialize (n, dim, t) -> (env, Declare (n, dim, t)) | env, ret -> (env, ret) )
  | {l= LIndex {e; _}; _} -> (
    match getLDecl env e with env, Initialize (n, dim, t) -> (env, Declare (n, dim, t)) | env, ret -> (env, ret) )
  | _ ->
      failwith "getLDecl: LTuple"

module ApplyReplacements = struct
  let getReplacement code name (args : exp list) ret =
    let args_t = CCList.map (fun (e : exp) -> e.t) args in
    match Replacements.fun_to_fun code name args_t ret with Some path -> path | None -> Replacements.keyword code name

  let operation code op (e1 : exp) (e2 : exp) (t : type_) : exp_d =
    match Replacements.op_to_fun code op e1.t e2.t t with
    | Some path ->
        ECall {path; args= [e1; e2]}
    | None ->
        EOp (op, e1, e2)

  (* The operations on int16 saturate, so they are computed as int and the result is converted *)
  let saturate code (e : exp) : exp = {e with e= ECall {path= Replacements.int_to_int16 code; args= [e]}; t= C.int16_t}

  let widen code (e : exp) : exp =
    match Replacements.int16_to_int code with Some path -> C.ecall path [e] C.int_t | None -> e

  let exp =
    Mapper.make
    @@ fun (env : context) state (e : exp) ->
    match e with
    | {e= EId name; _} ->
        let name = Replacements.variable env.args.code name in
        (state, {e with e= EId name})
    | {e= EOp (((OpAdd | OpSub | OpMul | OpDiv | OpMod | OpLsh) as op), e1, e2); t= {t= TInt16; _}; _} ->
        let code = env.args.code in
        let result = {e with e= operation code op (widen code e1) (widen code e2) C.int_t; t= C.int_t} in
        (state, saturate code result)
    | { e= EUnOp (UOpNeg, ({e= ECall _ | EId _ | EMember _ | ETMember _ | EIndex _ | EOp _ | EUnOp _ | EIf _; _} as e1))
      ; t= {t= TInt16; _}
      ; _ } ->
        let code = env.args.code in
        (state, saturate code {e with e= EUnOp (UOpNeg, widen code e1); t= C.int_t})
    | {e= EOp (op, e1, e2); _} ->
        (state, {e with e= operation env.args.code op e1 e2 e.t})
    | {e= ECall {path; args}; t= ret; _} ->
        let path = getReplacement env.args.code path args ret in
        let path = getExtCall env path in
        (state, {e with e= ECall {path; args}})
    | {e= EMember (e1, name); _} ->
        (state, {e with e= EMember (e1, Replacements.member env.args.code name)})
    | {e= ERecord {path; elems}; _} ->
        let elems = CCList.map (fun (name, value) -> (Replacements.member env.args.code name, value)) elems in
        (state, {e with e= ERecord {path; elems}})
    | _ ->
        (state, e)

  let lexp =
    Mapper.make
    @@ fun (env : context) state (e : lexp) ->
    match e with
    | {l= LId name; _} ->
        let name = Replacements.variable env.args.code name in
        (state, {e with l= LId name})
    | {l= LMember (l, name); _} ->
        (state, {e with l= LMember (l, Replacements.member env.args.code name)})
    | _ ->
        (state, e)

  let dexp =
    Mapper.make
    @@ fun (env : context) state (e : dexp) ->
    match e with
    | {d= DId (name, dim); _} ->
        let name = Replacements.variable env.args.code name in
        (state, {e with d= DId (name, dim)})

  let param =
    Mapper.make
    @@ fun (env : context) state (p : param) ->
    let name = Replacements.variable env.args.code p.name in
    (state, {p with name})

  let mapper = {Mapper.identity with exp; lexp; dexp; param}
end

(* Whether the statements after this one can be executed *)
let rec completes (s : stmt) : bool =
  match s.s with
  | StmtReturn _ | StmtWhile ({e= EBool true; _}, _) ->
      false
  | StmtBlock stmts ->
      CCList.for_all completes stmts
  | StmtIf (_, then_, Some else_) ->
      completes then_ || completes else_
  | StmtSwitch (_, cases, Some default) ->
      completes default || CCList.exists (fun (_, body) -> completes body) cases
  | StmtDecl _ | StmtBind _ | StmtIf (_, _, None) | StmtWhile _ | StmtSwitch (_, _, None) ->
      true

(* Java, Lua and Zig reject the statements that are never executed *)
let rec removeUnreachable (stmts : stmt list) : stmt list =
  match stmts with
  | [] ->
      []
  | {s= StmtBlock inner; _} :: rest ->
      removeUnreachable (inner @ rest)
  | s :: rest ->
      if completes s then s :: removeUnreachable rest else [s]

let makeBlock stmts = match removeUnreachable stmts with [h] -> h | stmts -> C.sblock stmts

let rec stmt (context : context) (env : env) (s : stmt) : 'a * stmt list =
  match s with
  | {s= StmtDecl ({d= DId _; _}, Some init); _} ->
      let env, stmts = getNecessaryDeclarations env init in
      (env, stmts @ [s])
  | {s= StmtDecl ({d= DId (n, dim); t; _}, None); _} ->
      let decl = Map.add n (dim, t) env.decl in
      ({env with decl}, [])
  | {s= StmtBind ({l= LWild; _}, ({e= ECall _; _} as rhs)); _} ->
      let env, stmts = getNecessaryDeclarations env rhs in
      (env, stmts @ [C.sbind_wild rhs])
  | {s= StmtBind ({l= LWild; _}, _); _} ->
      (env, [])
  | {s= StmtBind (lhs, rhs); _} -> (
      let env, rhs_stmts = getNecessaryDeclarations env rhs in
      let env, index_stmts = getIndexDeclarations env lhs in
      let stmts = rhs_stmts @ index_stmts in
      match getLDecl env lhs with
      | env, Nothing ->
          (env, stmts @ [C.sbind lhs rhs])
      | env, Initialize (n, size, t) ->
          (env, stmts @ [C.sdecl ~size ~init:rhs n t])
      | env, Declare (n, size, t) ->
          (env, stmts @ [C.sdecl_init ~size n (getInitRHS env.code t) t; C.sbind lhs rhs]) )
  | {s= StmtReturn e; _} ->
      let env, stmts = getPendingDeclarations env in
      (env, stmts @ [C.sreturn e])
  | {s= StmtIf (cond, then_, Some else_); _} ->
      let env, stmts = getPendingDeclarations env in
      let env, then_ = stmt context env then_ in
      let env, else_ = stmt context env else_ in
      (env, stmts @ [C.sif cond (makeBlock then_) (Some (makeBlock else_))])
  | {s= StmtIf (cond, then_, None); _} ->
      let env, stmts = getPendingDeclarations env in
      let env, then_ = stmt context env then_ in
      (env, stmts @ [C.sif cond (makeBlock then_) None])
  | {s= StmtWhile (cond, body); _} ->
      let env, stmts = getPendingDeclarations env in
      let env, body = stmt context env body in
      (env, stmts @ [C.swhile cond (makeBlock body)])
  | {s= StmtBlock body; _} ->
      let env, stmts =
        CCList.fold_left
          (fun (env, acc) s ->
            let env, stmts = stmt context env s in
            (env, stmts :: acc) )
          (env, []) body
      in
      (env, CCList.flatten (CCList.rev stmts))
  | {s= StmtSwitch (cond, cases, default); _} ->
      let env, stmts = getPendingDeclarations env in
      let env, cases_rev =
        CCList.fold_left
          (fun (env, acc) (e, case) ->
            let env, case = stmt context env case in
            (env, (e, makeBlock case) :: acc) )
          (env, []) cases
      in
      let env, default =
        match default with
        | None ->
            (env, None)
        | Some default ->
            let env, default = stmt context env default in
            (env, Some (makeBlock default))
      in
      (env, stmts @ [C.sswitch cond (CCList.rev cases_rev) default])

and stmt_list (context : context) (env : env) stmts =
  let env, stmts_rev =
    CCList.fold_left
      (fun (env, acc) s ->
        let env, stmts = stmt context env s in
        (env, stmts :: acc) )
      (env, []) stmts
  in
  (env, CCList.rev stmts_rev)

module Cases = CCSet.Make (Int)

let rec tryCreateSwitchLoop id seen cases (next : stmt option) =
  match next with
  | None ->
      Some (CCList.rev cases, None)
  | Some {s= StmtIf ({e= EOp (OpEq, nid, ({e= EInt n; _} as i)); _}, stmt, next); _} when Compare.exp id nid = 0 ->
      (* A repeated case is never used, and it is not valid in a switch *)
      if Cases.mem n seen then tryCreateSwitchLoop id seen cases next
      else tryCreateSwitchLoop id (Cases.add n seen) ((i, stmt) :: cases) next
  | Some def ->
      Some (CCList.rev cases, Some def)

(* A switch evaluates the value once, and the comparisons that it replaces do it once each *)
let canBeSwitch (id : exp) : bool = Effects.isPure Effects.unknown_program id

let tryCreateSwitch e =
  match e with
  | {s= StmtIf ({e= EOp (OpEq, id, ({e= EInt n; _} as i)); _}, stmt, next); _} when canBeSwitch id -> (
    match tryCreateSwitchLoop id (Cases.singleton n) [(i, stmt)] next with
    | Some ((_ :: _ :: _ as cases), def) ->
        C.sswitch id cases def
    | _ ->
        e )
  | _ ->
      e

let makeSingleBlock stmts = match stmts with [] -> C.sblock [] | [stmt] -> stmt | _ -> C.sblock stmts

let rec createSwitch (block : stmt) =
  match block.s with
  | StmtBlock stmts ->
      let stmts = createSwitchList stmts in
      makeSingleBlock stmts
  | StmtIf (cond, then_, else_) -> (
      let block = C.sif cond (createSwitch then_) else_ in
      match tryCreateSwitch block with
      | {s= StmtIf (cond, then_, Some else_); _} ->
          C.sif cond then_ (Some (createSwitch else_))
      | {s= StmtSwitch (e, cases, def); _} ->
          C.sswitch e (CCList.map (fun (cond, body) -> (cond, createSwitch body)) cases) (Option.map createSwitch def)
      | result ->
          result )
  | StmtWhile (cond, body) ->
      C.swhile cond (createSwitch body)
  | _ ->
      block

and createSwitchList stmts = match stmts with [] -> [] | h :: t -> createSwitch h :: createSwitchList t

let function_info (info : Core.Prog.function_info) : function_info =
  {original_name= info.original_name; is_root= info.is_root}

let function_def (context : context) (def : Core.Prog.function_def) : function_def =
  let name = Replacements.keyword context.args.code def.name in
  let args = def.args in
  let args_t, ret_t = def.t in
  {name; args; t= (args_t, ret_t); tags= def.tags; loc= def.loc; info= function_info def.info}

let top_stmt (context : context) (top : Core.Prog.top_stmt) : top_stmt option =
  match top with
  | {top= TopFunction (def, _); _} when Pparser.Ptags.has def.tags "placeholder" ->
      None
  | {top= TopFunction (def, body); loc} ->
      let _, body = stmt context (default_env context.args) body in
      let def = function_def context def in
      Some {top= TopFunction (def, createSwitch (makeBlock body)); loc}
  | {top= TopType descr; loc} ->
      let rename (name, t, tags, loc) = (Replacements.member context.args.code name, t, tags, loc) in
      Some {top= TopType {descr with members= CCList.map rename descr.members}; loc}
  | {top= TopAlias {path; alias_of}; loc} ->
      Some {top= TopAlias {path; alias_of}; loc}
  | {top= TopExternal (def, name); loc} ->
      let def = function_def context def in
      Some {top= TopExternal (def, name); loc}
  | {top= TopConstant (path, dims, t, e, tags); loc} ->
      let path = Replacements.keyword context.args.code path in
      Some {top= TopConstant (path, dims, t, e, tags); loc}

let registerExternalNames (args : Util.Args.args) (stmts : Core.Prog.top_stmt list) =
  CCList.fold_left
    (fun acc s ->
      match s with
      | Core.Prog.{top= TopExternal (def, Some name); _} when args.code = JavaCode ->
          Map.add def.name ("External." ^ name) acc
      | Core.Prog.{top= TopExternal (def, Some name); _} ->
          Map.add def.name name acc
      | Core.Prog.{top= TopExternal (def, None); _} when args.code = JavaCode ->
          Map.add def.name ("External." ^ def.name) acc
      | _ ->
          acc )
    Map.empty stmts

let prog args stmts =
  let ext_names = registerExternalNames args stmts in
  let context = {args; ext_names} in
  let stmts = Int32bits.run args.code stmts in
  let _, stmts =
    (Mapper.mapper_list_expand Mapper.top_stmt) ApplyReplacements.mapper context (Mapper.defaultState ()) stmts
  in
  let stmts = CCList.flatten stmts in
  CCList.filter_map (top_stmt context) stmts
