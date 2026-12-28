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

(* Checks that a program is well formed: every name is declared before it is used, and the types of the
   expressions agree with the way they are used. The type checker guarantees it for the code of the user,
   so a problem found here is a bug in the pass that produced the program. It is used by the flag
   -verify, which checks the program after every stage.

   The checks are independent of each other: an expression with a wrong type does not hide the problems
   of the expressions that contain it, since every expression carries its type. *)

open Util
open Prog
module Map = Maps.Map
module Set = Maps.Set

type problem = {msg: string; loc: Loc.t}

type globals =
  { functions: function_def Map.t
  ; constants: type_ Map.t
  ; structs: struct_descr Map.t
  ; aliases: string Map.t (* The type that each alias names *)
  ; untyped: Set.t (* The functions of the runtime and of the extensions, whose types are unknown *) }

type scope =
  { globals: globals
  ; variables: type_ Map.t
  ; block: Set.t (* The variables declared in the current block. A nested block can declare them again. *)
  ; return: type_ }

let report (loc : Loc.t) (msg : string) (problems : problem list) : problem list = {msg; loc} :: problems

let printType (t : type_) : string = Pla.print (Print.print_type_ t)

(* The descriptions of the values are lazy because they are only used in the errors *)

(* {1 Types} *)

let rec structName (globals : globals) (name : string) : string =
  match Map.find_opt name globals.aliases with Some name -> structName globals name | None -> name

(* The original type kept in a void type and the constness are only used by the generators *)
let rec sameType (globals : globals) (t1 : type_) (t2 : type_) : bool =
  match (t1.t, t2.t) with
  | TVoid _, TVoid _
  | TInt, TInt
  | TInt16, TInt16
  | TReal, TReal
  | TString, TString
  | TBool, TBool
  | TFix16, TFix16
  | TEmptyType, TEmptyType ->
      true
  | TArray (n1, t1), TArray (n2, t2) ->
      n1 = n2 && sameType globals t1 t2
  | TList t1, TList t2 ->
      sameType globals t1 t2
  | TStruct s1, TStruct s2 ->
      String.equal (structName globals s1.path) (structName globals s2.path)
  | TTuple l1, TTuple l2 ->
      CCList.equal (sameType globals) l1 l2
  | ( ( TVoid _
      | TInt
      | TInt16
      | TReal
      | TString
      | TBool
      | TFix16
      | TEmptyType
      | TArray _
      | TList _
      | TStruct _
      | TTuple _ )
    , _ ) ->
      false

let expect (globals : globals) (loc : Loc.t) (what : string Lazy.t) ~(expected : type_) ~(got : type_) problems =
  if sameType globals expected got then problems
  else
    report loc
      (Printf.sprintf "%s has type '%s' instead of '%s'" (Lazy.force what) (printType got) (printType expected))
      problems

let expectOneOf (loc : Loc.t) (what : string Lazy.t) (types : type_d_ list) (got : type_) problems =
  if CCList.mem ~eq:( = ) got.t types then problems
  else report loc (Printf.sprintf "%s cannot have type '%s'" (Lazy.force what) (printType got)) problems

let numbers = [TInt; TInt16; TReal; TFix16]

let integers = [TInt; TInt16]

let fractional = [TReal; TFix16]

let memberType (globals : globals) (t : type_) (name : string) : type_ option =
  match t.t with
  | TStruct {path; _} ->
      let descr = Map.find_opt (structName globals path) globals.structs in
      Option.bind descr (fun (s : struct_descr) ->
          CCList.find_map (fun (n, t, _, _) -> if String.equal n name then Some t else None) s.members )
  | _ ->
      None

let elementType (t : type_) : type_ option = match t.t with TArray (_, t) | TList t -> Some t | _ -> None

(* {1 Expressions} *)

let checkElement (globals : globals) (loc : Loc.t) ~(container : type_) ~(index : type_) (t : type_) problems =
  let problems = expect globals loc (lazy "The index") ~expected:C.int_t ~got:index problems in
  match elementType container with
  | Some element ->
      expect globals loc (lazy "The element") ~expected:element ~got:t problems
  | None ->
      report loc (Printf.sprintf "A value of type '%s' is indexed" (printType container)) problems

let checkMember (globals : globals) (loc : Loc.t) (container : type_) (name : string) (t : type_) problems =
  match memberType globals container name with
  | Some member ->
      expect globals loc (lazy (Printf.sprintf "The member '%s'" name)) ~expected:member ~got:t problems
  | None ->
      report loc (Printf.sprintf "The type '%s' has no member '%s'" (printType container) name) problems

let checkVariable (scope : scope) (loc : Loc.t) (name : string) (t : type_) problems =
  let found =
    match Map.find_opt name scope.variables with Some t -> Some t | None -> Map.find_opt name scope.globals.constants
  in
  match found with
  | Some expected ->
      expect scope.globals loc (lazy (Printf.sprintf "The variable '%s'" name)) ~expected ~got:t problems
  | None ->
      report loc (Printf.sprintf "The variable '%s' is not declared" name) problems

let checkOperator (globals : globals) (e : exp) (op : operator) (e1 : exp) (e2 : exp) problems =
  let name = Pla.print (Print.print_operator op) in
  let operand = lazy (Printf.sprintf "An operand of '%s'" name) in
  let problems =
    expect globals e.loc (lazy (Printf.sprintf "The second operand of '%s'" name)) ~expected:e1.t ~got:e2.t problems
  in
  let result expected problems =
    expect globals e.loc (lazy (Printf.sprintf "The result of '%s'" name)) ~expected ~got:e.t problems
  in
  match op with
  | OpAdd ->
      problems |> expectOneOf e.loc operand (TString :: numbers) e1.t |> result e1.t
  | OpSub | OpMul | OpDiv | OpMod ->
      problems |> expectOneOf e.loc operand numbers e1.t |> result e1.t
  | OpBor | OpBand | OpBxor | OpLsh | OpRsh ->
      problems |> expectOneOf e.loc operand integers e1.t |> result e1.t
  | OpLand | OpLor ->
      problems |> expectOneOf e.loc operand [TBool] e1.t |> result C.bool_t
  | OpEq | OpNe | OpLt | OpLe | OpGt | OpGe ->
      result C.bool_t problems

(* The builtin functions that work with several types are described by how their types are related *)
let checkBuiltin (globals : globals) (e : exp) (builtin : Builtin.t) (args : exp list) problems =
  let name = Builtin.name builtin in
  let what = lazy (Printf.sprintf "The argument of '%s'" name) in
  let result expected problems =
    expect globals e.loc (lazy (Printf.sprintf "The result of '%s'" name)) ~expected ~got:e.t problems
  in
  let arity n problems =
    if CCList.length args = n then problems
    else report e.loc (Printf.sprintf "'%s' has %i arguments" name (CCList.length args)) problems
  in
  let all check problems = CCList.fold_left (fun problems (arg : exp) -> check arg problems) problems args in
  let sameAsResult = all (fun arg -> expect globals arg.loc what ~expected:e.t ~got:arg.t) in
  let converted = all (fun arg -> expectOneOf arg.loc what (TBool :: TString :: numbers) arg.t) in
  match builtin with
  | Abs ->
      problems |> arity 1 |> sameAsResult |> expectOneOf e.loc what numbers e.t
  | Min | Max ->
      problems |> arity 2 |> sameAsResult |> expectOneOf e.loc what numbers e.t
  | Clip ->
      problems |> arity 3 |> sameAsResult |> expectOneOf e.loc what numbers e.t
  | Acos | Asin | Atan | Ceil | Cos | Cosh | Exp | Floor | Log | Log10 | Sin | Sinh | Sqrt | Tan | Tanh ->
      problems |> arity 1 |> sameAsResult |> expectOneOf e.loc what fractional e.t
  | Atan2 | Pow ->
      problems |> arity 2 |> sameAsResult |> expectOneOf e.loc what fractional e.t
  | Bool ->
      problems |> arity 1 |> converted |> result C.bool_t
  | Fix16 ->
      problems |> arity 1 |> converted |> result C.fix16_t
  | Int ->
      problems |> arity 1 |> converted |> result C.int_t
  | Int16 ->
      problems |> arity 1 |> converted |> result C.int16_t
  (* It converts to fixed-point when the program is compiled with '-real fixed' *)
  | Real ->
      problems |> arity 1 |> converted |> expectOneOf e.loc (lazy "The result of 'real'") fractional e.t
  | String ->
      problems |> arity 1 |> converted |> result C.string_t
  | Eps | Pi | Random | Samplerate ->
      problems |> arity 0 |> expectOneOf e.loc what fractional e.t
  | Irandom ->
      problems |> arity 0 |> result C.int_t
  | Not ->
      problems |> arity 1 |> sameAsResult |> result C.bool_t
  | Length | Size | ListSize | ListCapacity ->
      problems |> arity 1 |> result C.int_t
  | WrapArray | ListAppend | ListClear | ListGet | ListInsert | ListRemove | ListReserve | ListSet ->
      problems

let checkCall (globals : globals) (e : exp) (path : string) (args : exp list) problems =
  match (Map.find_opt path globals.functions, Builtin.of_name path) with
  | _ when Set.mem path globals.untyped ->
      problems
  | Some def, _ when CCList.length def.args <> CCList.length args ->
      let expected = CCList.length def.args in
      let msg = Printf.sprintf "'%s' has %i arguments instead of %i" path (CCList.length args) expected in
      report e.loc msg problems
  | Some def, _ ->
      let checkArgument problems (param : param) (arg : exp) =
        let what = lazy (Printf.sprintf "The argument '%s' of '%s'" param.name path) in
        expect globals arg.loc what ~expected:param.t ~got:arg.t problems
      in
      CCList.fold_left2 checkArgument problems def.args args
      |> expect globals e.loc (lazy (Printf.sprintf "The result of '%s'" path)) ~expected:(snd def.t) ~got:e.t
  | None, None when String.equal path Effects.copy_name ->
      let check problems (arg : exp) =
        expect globals arg.loc (lazy "The copied value") ~expected:e.t ~got:arg.t problems
      in
      CCList.fold_left check problems args
  | None, Some builtin ->
      checkBuiltin globals e builtin args problems
  | None, None ->
      report e.loc (Printf.sprintf "The function '%s' is not declared" path) problems

let rec exp (scope : scope) (problems : problem list) (e : exp) : problem list =
  let globals = scope.globals in
  let expectType what expected problems = expect globals e.loc what ~expected ~got:e.t problems in
  match e.e with
  | EUnit | EEmptyValue ->
      problems
  | EBool _ ->
      expectType (lazy "A boolean") C.bool_t problems
  | EInt _ ->
      expectOneOf e.loc (lazy "An integer") integers e.t problems
  | EReal _ ->
      expectType (lazy "A real number") C.real_t problems
  | EFixed _ ->
      expectType (lazy "A fixed-point number") C.fix16_t problems
  | EString _ ->
      expectType (lazy "A string") C.string_t problems
  | EId name ->
      checkVariable scope e.loc name e.t problems
  | EUnOp (UOpNeg, value) ->
      exp scope problems value
      |> expectType (lazy "The result of '-'") value.t
      |> expectOneOf e.loc (lazy "A negated value") numbers e.t
  | EUnOp (UOpNot, value) ->
      exp scope problems value
      |> expectType (lazy "The result of 'not'") value.t
      |> expectType (lazy "A negated condition") C.bool_t
  | EOp (op, e1, e2) ->
      let problems = exp scope (exp scope problems e1) e2 in
      checkOperator globals e op e1 e2 problems
  | EIndex {e= container; index} ->
      let problems = exp scope (exp scope problems container) index in
      checkElement globals e.loc ~container:container.t ~index:index.t e.t problems
  | EArray elems -> (
      let problems = CCList.fold_left (exp scope) problems elems in
      let checkElems element problems =
        let check problems (elem : exp) =
          expect globals elem.loc (lazy "An element of the array") ~expected:element ~got:elem.t problems
        in
        CCList.fold_left check problems elems
      in
      match e.t.t with
      | TArray (size, element) when size = CCList.length elems ->
          checkElems element problems
      | TList element ->
          checkElems element problems
      | _ ->
          let msg = Printf.sprintf "An array of %i elements has type '%s'" (CCList.length elems) (printType e.t) in
          report e.loc msg problems )
  | ECall {path; args} ->
      let problems = CCList.fold_left (exp scope) problems args in
      checkCall globals e path args problems
  | EIf {cond; then_; else_} ->
      CCList.fold_left (exp scope) problems [cond; then_; else_]
      |> expect globals cond.loc (lazy "The condition") ~expected:C.bool_t ~got:cond.t
      |> expect globals then_.loc (lazy "The value of the condition") ~expected:e.t ~got:then_.t
      |> expect globals else_.loc (lazy "The value of the condition") ~expected:e.t ~got:else_.t
  | ETuple elems ->
      let problems = CCList.fold_left (exp scope) problems elems in
      let t = {e.t with t= TTuple (CCList.map (fun (e : exp) -> e.t) elems)} in
      expectType (lazy "The tuple") t problems
  | EMember (container, name) ->
      exp scope problems container |> checkMember globals e.loc container.t name e.t
  | ETMember (container, index) -> (
      let problems = exp scope problems container in
      match container.t.t with
      | TTuple elems when index < CCList.length elems ->
          expectType (lazy "The element of the tuple") (CCList.nth elems index) problems
      | _ ->
          report e.loc (Printf.sprintf "The type '%s' has no element %i" (printType container.t) index) problems )
  | ERecord {elems; _} ->
      let checkElem problems (name, (value : exp)) =
        exp scope problems value |> checkMember globals value.loc e.t name value.t
      in
      CCList.fold_left checkElem problems elems

let rec lexp (scope : scope) (problems : problem list) (l : lexp) : problem list =
  match l.l with
  | LWild ->
      problems
  | LId name ->
      checkVariable scope l.loc name l.t problems
  | LMember (container, name) ->
      lexp scope problems container |> checkMember scope.globals l.loc container.t name l.t
  | LIndex {e= container; index} ->
      let problems = exp scope (lexp scope problems container) index in
      checkElement scope.globals l.loc ~container:container.t ~index:index.t l.t problems
  | LTuple elems ->
      CCList.fold_left (lexp scope) problems elems

(* {1 Statements} *)

(* Returns the scope of the statements that follow *)
let rec stmt ((scope, problems) : scope * problem list) (s : stmt) : scope * problem list =
  let condition problems (e : exp) =
    expect scope.globals e.loc (lazy "The condition") ~expected:C.bool_t ~got:e.t (exp scope problems e)
  in
  let nested problems s = snd (stmt (scope, problems) s) in
  match s.s with
  | StmtDecl ({d= DId (name, _); t; loc}, value) ->
      let checkValue (value : exp) =
        exp scope problems value
        |> expect scope.globals value.loc (lazy (Printf.sprintf "The value of '%s'" name)) ~expected:t ~got:value.t
      in
      let problems = Option.fold ~none:problems ~some:checkValue value in
      let problems =
        if Set.mem name scope.block then
          report loc (Printf.sprintf "The variable '%s' is already declared" name) problems
        else problems
      in
      ({scope with variables= Map.add name t scope.variables; block= Set.add name scope.block}, problems)
  (* The calls whose result is discarded are given the type void *)
  | StmtBind ({l= LWild; _}, {e= ECall {args; _}; t= {t= TVoid _; _}; _}) ->
      (scope, CCList.fold_left (exp scope) problems args)
  | StmtBind ({l= LWild; _}, value) ->
      (scope, exp scope problems value)
  | StmtBind (target, value) ->
      let problems = exp scope (lexp scope problems target) value in
      (scope, expect scope.globals s.loc (lazy "The assigned value") ~expected:target.t ~got:value.t problems)
  | StmtReturn value ->
      let problems = exp scope problems value in
      (scope, expect scope.globals s.loc (lazy "The returned value") ~expected:scope.return ~got:value.t problems)
  | StmtBlock stmts ->
      (scope, snd (CCList.fold_left stmt ({scope with block= Set.empty}, problems) stmts))
  | StmtIf (cond, then_, else_) ->
      let problems = nested (condition problems cond) then_ in
      (scope, CCOption.fold nested problems else_)
  | StmtWhile (cond, body) ->
      (scope, nested (condition problems cond) body)
  | StmtSwitch (value, cases, default) ->
      let checkCase problems ((case : exp), body) =
        let problems =
          expect scope.globals case.loc (lazy "The case") ~expected:value.t ~got:case.t (exp scope problems case)
        in
        nested problems body
      in
      let problems = CCList.fold_left checkCase (exp scope problems value) cases in
      (scope, CCOption.fold nested problems default)

(* {1 Programs} *)

let addDeclaration (globals : globals) (s : top_stmt) : globals =
  match s.top with
  | TopExternal ({name; args= []; loc; _}, None) when loc == Loc.default ->
      {globals with untyped= Set.add name globals.untyped}
  | TopFunction (def, _) | TopExternal (def, _) ->
      {globals with functions= Map.add def.name def globals.functions}
  | TopConstant (name, _, t, _, _) ->
      {globals with constants= Map.add name t globals.constants}
  | TopType descr ->
      {globals with structs= Map.add descr.path descr globals.structs}
  | TopAlias {path; alias_of} ->
      {globals with aliases= Map.add path alias_of globals.aliases}

let topStmt (globals : globals) (problems : problem list) (s : top_stmt) : problem list =
  let scope return = {globals; variables= Map.empty; block= Set.empty; return} in
  match s.top with
  | TopFunction (def, body) ->
      let addParam variables (param : param) = Map.add param.name param.t variables in
      let scope = {(scope (snd def.t)) with variables= CCList.fold_left addParam Map.empty def.args} in
      snd (stmt (scope, problems) body)
  | TopConstant (name, _, t, value, _) ->
      exp (scope C.void_t) problems value
      |> expect globals value.loc (lazy (Printf.sprintf "The value of '%s'" name)) ~expected:t ~got:value.t
  | TopExternal _ | TopType _ | TopAlias _ ->
      problems

(** The problems of the program, in source order *)
let check (prog : prog) : problem list =
  let empty =
    { functions= Map.empty
    ; constants= Map.empty
    ; structs= Map.empty
    ; aliases= Map.empty
    ; untyped= Set.of_list Serializer.runtime_functions }
  in
  let globals = CCList.fold_left addDeclaration empty prog in
  CCList.rev (CCList.fold_left (topStmt globals) [] prog)

let max_reported = 10

(** Raises an error if the program is not well formed. [stage] names what produced it. *)
let run (stage : string) (prog : prog) : unit =
  let error {msg; loc} =
    Error.makeError (Printf.sprintf "Internal error: the program is not valid after '%s'. %s" stage msg) loc
  in
  match Profile.time "Verify" (fun () -> check prog) with
  | [] ->
      ()
  | problems ->
      raise (Error.Errors (CCList.map error (CCList.take max_reported problems)))
