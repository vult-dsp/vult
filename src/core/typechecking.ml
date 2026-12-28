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
open Util
open Pparser
open Env
open Typed

let context_name = Env.context_name

(* Helper functions to create common contexts *)
let normal_context = {Env.in_constant= false; in_generic_arg= false}

let constant_context = {Env.in_constant= true; in_generic_arg= false}

let generic_arg_context = {Env.in_constant= false; in_generic_arg= true}

(* The type with the bindings of its variables followed *)
let resolve (env : env) (t : type_) : type_ = Subst.walk env.subst t

(* Whether all the parts of the type are already decided *)
let isKnownType (env : env) (t : type_) : bool =
  let rec known (t : type_) =
    match t.tx with
    | TENoReturn _ | TEUnbound _ | TEOption _ ->
        false
    | TEId _ | TESize _ ->
        true
    | TEComposed (_, elems) ->
        CCList.for_all known elems
    | TEFunction (args, ret) ->
        CCList.for_all known (ret :: args)
  in
  known (Subst.zonk env.subst t)

let printType (env : env) (t : type_) : Pla.t = Subst.printType env.subst t

let isConst (env : env) (t : type_) : bool = Subst.isConst env.subst t

let setTypeMut (env : env) (t : type_) : env = {env with subst= Subst.setMut env.subst t}

let unifyConstness (env : env) (t1 : type_) (t2 : type_) : env = {env with subst= Subst.unifyConstness env.subst t1 t2}

(* Unifies the types, returning None when they do not unify *)
let unify ?(bind = false) (env : env) (t1 : type_) (t2 : type_) : env option =
  Option.map (fun subst -> {env with subst}) (Subst.unify ~bind env.subst t1 t2)

let pathString = Typed.pathString

(* Why two types failed to unify. Tuples are diagnosed element by element so that the error can
   name the offending element instead of printing both tuples in full. *)
type unify_failure =
  | TypeMismatch
  | TupleSizeMismatch of {expected: int; got: int}
  | TupleElementMismatch of {index: int; expected: type_; got: type_}

(* Returns the index and types of the first pair of elements that do not unify, unifying the
   elements before it. *)
let findTupleElementMismatch ~bind (env : env) (expected : type_ list) (got : type_ list) : env * unify_failure =
  let rec loop env index expected got =
    match (expected, got) with
    | e :: expected, g :: got -> (
      match unify ~bind env e g with
      | Some env ->
          loop env (index + 1) expected got
      | None ->
          (env, TupleElementMismatch {index; expected= e; got= g}) )
    | [], _ | _, [] ->
        (env, TypeMismatch)
  in
  loop env 0 expected got

(* Called after [unify] failed. Re-unifying the elements only fails at the element that caused the
   original failure. Returns the environment where the elements before it are unified, which is
   used to print the types. *)
let diagnoseUnifyFailure ~bind (env : env) (expected : type_) (got : type_) : env * unify_failure =
  match ((resolve env expected).tx, (resolve env got).tx) with
  | TEComposed ("tuple", e1), TEComposed ("tuple", e2) ->
      let expected_n = CCList.length e1 in
      let got_n = CCList.length e2 in
      if expected_n <> got_n then (env, TupleSizeMismatch {expected= expected_n; got= got_n})
      else findTupleElementMismatch ~bind env e1 e2
  | _ ->
      (env, TypeMismatch)

let typeMismatchMessage (env : env) (expected : type_) (got : type_) : string =
  let expected = printType env expected in
  let got = printType env got in
  Pla.print {%pla|This expression has type '<#got#>' but '<#expected#>' was expected|}

let quotedNames (names : string list) : string = String.concat ", " (CCList.map (fun n -> "'" ^ n ^ "'") names)

let noRecordTypeMessage (members : string list) : string =
  "The type of this value cannot be determined: no record type has the members " ^ quotedNames members
  ^ " with the types they are used with."

(* Uses the member [m] of a value whose type is not known yet. The type of the value is guessed
   among the record types that have the member. Returns the type of the member. *)
let useGuessedMember (env : env) ~(read : bool) (value : type_) (value_loc : Loc.t) (m : string) (loc : Loc.t) :
    env * type_ =
  (* The member of a value that is written shares its constness, like the members of known records *)
  let env, t = Env.fresh env (C.unbound loc) in
  let t = if read then t else {t with const= value.const} in
  let use : Subst.member_use = {name= m; t; owner= value; read} in
  match Env.recordCandidates env (fun members -> Option.is_some (Env.Map.find m members)) with
  | [] ->
      Error.raiseError ("No record type has a member named '" ^ m ^ "'.") loc
  | candidates -> (
    match Subst.guessType env.subst value RecordGuess candidates [use] value_loc with
    | Ok subst ->
        ({env with subst}, t)
    | Error (NoRecordType members) ->
        Error.raiseError (noRecordTypeMessage members) loc
    | Error (Mismatch | NoCommonAlternative _) ->
        Error.raiseError (noRecordTypeMessage [m]) loc )

(* Tells how to fix a type mismatch, if it is known *)
type mismatch_hint = env -> expected:type_ -> got:type_ -> Error.advice option

let noHint : mismatch_hint = fun _ ~expected:_ ~got:_ -> None

(* The name of a builtin type. A type that can be 'real' or 'fix16', like the arguments of the
   mathematical functions, counts as 'real'. *)
let rec builtinTypeName (env : env) (t : type_) : string option =
  match (resolve env t).tx with
  | TEId {id; n= None; _} ->
      Some id
  | TEOption (_, alternatives) ->
      CCList.find_opt (String.equal "real") (CCList.filter_map (builtinTypeName env) alternatives)
  | TEId _ | TENoReturn _ | TEUnbound _ | TESize _ | TEComposed _ | TEFunction _ ->
      None

(* The literals are written with the type that is expected and the other numbers are converted *)
let conversionHint (e : exp) : mismatch_hint =
 fun env ~expected ~got ->
  let replaceWith hint replacement = Some (Error.advice ~fix:(Error.replaceWith e.loc replacement) hint) in
  match (builtinTypeName env expected, builtinTypeName env got, e.e) with
  | Some "real", Some "int", EInt n ->
      replaceWith (Printf.sprintf "Write it as '%i.0'." n) (Printf.sprintf "%i.0" n)
  | Some "fix16", Some "int", EInt n ->
      replaceWith (Printf.sprintf "Write it as '%i.0x'." n) (Printf.sprintf "%i.0x" n)
  | Some (("real" | "int" | "fix16") as name), Some ("real" | "int" | "fix16"), EId variable ->
      replaceWith (Printf.sprintf "Convert it with '%s(...)'." name) (Printf.sprintf "%s(%s)" name variable)
  | Some (("real" | "int" | "fix16") as name), Some ("real" | "int" | "fix16"), _ ->
      Some (Error.advice (Printf.sprintf "Convert it with '%s(...)'." name))
  | Some "bool", Some ("real" | "int" | "fix16"), _ ->
      Some (Error.advice "Use a comparison, for example 'x <> 0'.")
  | _ ->
      None

(* In an operation any of the operands can be the wrong one: 'x * 2' and '2 * x' are both fixed by
   changing the literal *)
let operandsHint (operands : exp list) : mismatch_hint =
 fun env ~expected ~got ->
  let intLiteral (e : exp) = match e.e with EInt n -> Some (n, e.loc) | _ -> None in
  match (builtinTypeName env expected, builtinTypeName env got, CCList.find_map intLiteral operands) with
  | Some "real", Some "int", Some (n, loc) | Some "int", Some "real", Some (n, loc) ->
      let fix = Error.replaceWith loc (Printf.sprintf "%i.0" n) in
      Some (Error.advice ~fix (Printf.sprintf "Write '%i' as '%i.0'." n n))
  | Some "real", Some "int", None | Some "int", Some "real", None ->
      Some (Error.advice "Both operands need the same type: convert the integer with 'real(...)'.")
  | _ ->
      None

(* Points to the code that decided the expected type, unless it is in the line of the error *)
let originNotes (env : env) (expected : type_) (loc : Loc.t) : Error.note list =
  let t = resolve env expected in
  let is_same_line = Loc.line t.loc = Loc.line loc && String.equal (Loc.file t.loc) (Loc.file loc) in
  match t.tx with
  | (TEId _ | TEComposed _) when t.loc != Loc.default && not is_same_line ->
      [{note_loc= t.loc; note= Printf.sprintf "The type '%s' comes from here." (Pla.print (printType env t))}]
  | TEId _ | TEComposed _ | TENoReturn _ | TEUnbound _ | TESize _ | TEOption _ | TEFunction _ ->
      []

(* Unifies [t1] (the expected type) with [t2] (the type found at [loc]), raising an error if they
   do not match. When [t2] belongs to a tuple literal, [elem_locs] holds the locations of its
   elements, which are used to point at the offending element. *)
let unifyRaise ?(bind = false) ?(elem_locs = []) ?(hint = noHint) (env : env) (loc : Loc.t) (t1 : type_) (t2 : type_) :
    env =
  match Subst.unifyResult ~bind env.subst t1 t2 with
  | Ok subst ->
      {env with subst}
  | Error (NoCommonAlternative {message; loc}) ->
      Error.raiseError message loc
  | Error (NoRecordType members) ->
      Error.raiseError (noRecordTypeMessage members) loc
  | Error Mismatch -> (
    match diagnoseUnifyFailure ~bind env t1 t2 with
    | env, TypeMismatch ->
        let message = typeMismatchMessage env t1 t2 in
        let advice = hint env ~expected:t1 ~got:t2 in
        Error.raiseError ~code:TypeMismatch ?advice ~notes:(originNotes env t1 loc) message loc
    | _, TupleSizeMismatch {expected; got} ->
        let msg = Pla.print {%pla|This expression has <#got#i> elements but <#expected#i> were expected|} in
        Error.raiseError msg loc
    | env, TupleElementMismatch {index; expected; got} -> (
        let position = index + 1 in
        let element_msg =
          let expected = printType env expected in
          let got = printType env got in
          Pla.print {%pla|Element <#position#i> of this tuple has type '<#got#>' but '<#expected#>' was expected|}
        in
        match CCList.nth_opt elem_locs index with
        | Some elem_loc ->
            Error.raiseError element_msg elem_loc
        | None ->
            let tuple_msg = typeMismatchMessage env t1 t2 in
            Error.raiseError (element_msg ^ ". " ^ tuple_msg) loc ) )

(* The type of a declared variable: an array when its dimension is given *)
let declaredType (loc : Loc.t) (dims : int option) (s : supply) : supply * type_ =
  match dims with
  | Some n ->
      let s, size = C.size ~loc n s in
      let s, elem = C.unbound loc s in
      C.array ~loc ~size elem s
  | None ->
      C.unbound loc s

(* Like [unifyRaise] with an expected type that is created with fresh variables *)
let unifyFreshRaise (env : env) (loc : Loc.t) (make : type_ fresh) (t2 : type_) : env =
  let env, t1 = Env.fresh env make in
  unifyRaise env loc t1 t2

(* Like [unifyRaise] but takes the expression itself, so that tuple literals can report the
   location of the element that does not match. *)
let unifyExpRaise ?(bind = false) (env : env) (expected : type_) (e : exp) : env =
  let elem_locs = match e.e with ETuple elems -> CCList.map (fun (e : exp) -> e.loc) elems | _ -> [] in
  unifyRaise ~bind ~elem_locs ~hint:(conversionHint e) env e.loc expected e.t

(* Like [unifyExpRaise] with an expected type that is created with fresh variables *)
let unifyFreshExpRaise (env : env) (make : type_ fresh) (e : exp) : env =
  let env, expected = Env.fresh env make in
  unifyExpRaise env expected e

(* Only the arguments of a function can be arrays without size, and they are given one before
   their types are converted *)
let raiseMissingArraySize (loc : Loc.t) =
  Error.raiseError "Array type declaration missing size. Use 'array(type, size)' format (e.g., 'array(real, 10)')" loc

(* Convert a type with a mapping from generic parameter names to their unbound types *)
let rec type_in_m_with_generic_mapping (env : env) (generic_type_map : (string * type_) list) (t : Syntax.type_) :
    env * type_ =
  match t with
  | {t= STUnbound; loc} ->
      Env.fresh env (C.unbound loc)
  | {t= STGenericType id; loc} -> (
    (* Explicit generic type parameter - look up in the mapping *)
    match CCList.assoc_opt ~eq:String.equal id generic_type_map with
    | Some unbound_type ->
        (env, unbound_type)
    | None ->
        Error.raiseError (Printf.sprintf "Generic type parameter '%s' is not declared in the function" id) loc )
  | {t= STId path; loc} -> (
    match path with
    | {id; n= None; _} -> (
      (* Check if this is a generic type parameter *)
      match CCList.assoc_opt ~eq:String.equal id generic_type_map with
      | Some unbound_type ->
          (env, unbound_type)
      | None ->
          (* Regular type lookup *)
          let found = Env.lookType env path loc in
          Env.fresh env (C.path_t loc found.path) )
    | _ ->
        (* Regular type lookup *)
        let found = Env.lookType env path loc in
        Env.fresh env (C.path_t loc found.path) )
  | {t= STSize n; loc} ->
      let () =
        if n = 0 then
          let msg = "Empty arrays are not supported" in
          Error.raiseError msg loc
      in
      Env.fresh env (C.size ~loc n)
  | {t= STComposed ("array", [_]); loc} ->
      raiseMissingArraySize loc
  | {t= STComposed (name, l); loc} ->
      let env, l = CCList.fold_left_map (fun env t -> type_in_m_with_generic_mapping env generic_type_map t) env l in
      Env.fresh env (C.withConst loc (TEComposed (name, l)))

(* Helper to create a mapping from generic parameter names to unbound types *)
let createGenericTypeMapping (env : env) (generic_params : string list) (loc : Loc.t) : env * (string * type_) list =
  let fresh env name =
    let env, t = Env.fresh env (C.unbound loc) in
    (env, (name, t))
  in
  CCList.fold_left_map fresh env generic_params

(* Legacy wrapper for backwards compatibility - creates fresh mapping each time *)
let type_in_m_with_generics (env : env) (generic_params : string list) (t : Syntax.type_) : env * type_ =
  let env, generic_type_map = createGenericTypeMapping env generic_params t.loc in
  type_in_m_with_generic_mapping env generic_type_map t

let type_in_m (env : env) (t : Syntax.type_) : env * type_ = type_in_m_with_generics env [] t

(* The type is converted outside the context, and the environment continues with the variables it
   created *)
let type_in_c (env : env) (t : Syntax.type_) : env * type_ =
  let outside, t = type_in_m (Env.exitContext env) t in
  ({env with subst= outside.subst}, t)

let type_in_f (env : env) (t : Syntax.type_) : env * type_ =
  let outside, t = type_in_c (Env.exitFunction env) t in
  ({env with subst= outside.subst}, t)

(* The ordering operators are typed as 'a -> 'a -> bool so that they accept every numeric type,
   which also lets strings through. No backend agrees on what ordering two strings means, so they
   are rejected here. Equality and inequality stay available. *)
let checkOrderedOperands (env : env) (op : string) (e1 : exp) (e2 : exp) (loc : Loc.t) : unit =
  let isString (e : exp) = match (resolve env e.t).tx with TEId {id= "string"; n= None; _} -> true | _ -> false in
  match op with
  | ("<" | ">" | "<=" | ">=") when isString e1 || isString e2 ->
      Error.raiseError
        ("Strings cannot be compared with '" ^ op ^ "'. Only '==' and '<>' are available for strings.")
        loc
  | _ ->
      ()

(* The value of a literal, which ends in 'x' *)
let fixedLiteral (text : string) : float = float_of_string (String.sub text 0 (String.length text - 1))

let checkFixedRange (value : float) (loc : Loc.t) : unit =
  if value >= 32768.0 || value < -32768.0 then Error.raiseError (Error.fixedOutOfRange value) loc

(* The position of the argument that has to be exchanged with the one at [index] for the call to be
   correct. The call is checked again with each exchange. *)
let findSwappedArgument (env : env) (params : type_ list) (args : exp list) (index : int) : int option =
  let types = CCList.map (fun (e : exp) -> e.t) args in
  let exchange other =
    CCList.mapi
      (fun i t -> if i = index then CCList.nth types other else if i = other then CCList.nth types index else t)
      types
  in
  let unifyNext env param t = Option.bind env (fun env -> unify env param t) in
  let isCorrect other =
    other <> index && Option.is_some (CCList.fold_left2 unifyNext (Some env) params (exchange other))
  in
  if CCList.compare_lengths params types <> 0 then None
  else CCList.find_opt isCorrect (CCList.init (CCList.length types) Fun.id)

(* The conversion of an argument is only suggested if exchanging it with another one is not enough *)
let argumentHint (start : env) (params : type_ list) (args : exp list) (index : int) (arg : exp) : mismatch_hint =
 fun env ~expected ~got ->
  match findSwappedArgument start params args index with
  | Some other ->
      let first, second = (min index other + 1, max index other + 1) in
      Some (Error.advice (Printf.sprintf "The arguments %i and %i of the call seem to be swapped." first second))
  | None ->
      conversionHint arg env ~expected ~got

let applyFunction ?(hint : mismatch_hint option) (env : env) loc (args_t_in : type_ list) (ret : type_)
    (args_in : exp list) : env * type_ =
  let start = env in
  let hintOf index arg = Option.value ~default:(argumentHint start args_t_in args_in index arg) hint in
  let rec loop env index (args_t : type_ list) args =
    match (args_t, args) with
    | [], _ :: _ ->
        let required_n = CCList.length args_t_in in
        let got_n = CCList.length args_in in
        let loc = Loc.mergeList loc (CCList.map (fun (e : exp) -> e.loc) args_in) in
        let msg = Pla.print {%pla|Extra arguments in function call. Expecting <#required_n#i> but got <#got_n#i>.|} in
        Error.raiseError msg loc
    | _ :: _, [] ->
        let required_n = CCList.length args_t_in in
        let got_n = CCList.length args_in in
        let loc = Loc.mergeList loc (CCList.map (fun (e : exp) -> e.loc) args_in) in
        let msg = Pla.print {%pla|Missing arguments in function call. Expecting <#required_n#i> but got <#got_n#i>.|} in
        Error.raiseError msg loc
    | [], [] ->
        (env, ret)
    | h :: args_t, (ht : exp) :: args ->
        let env = unifyRaise ~hint:(hintOf index ht) env ht.loc h ht.t in
        loop env (index + 1) args_t args
  in
  loop env 0 args_t_in args_in

let rec markExpMutable (env : env) (exp : exp) loc : env =
  match exp.e with
  | EId name when String.equal name context_name -> (
    match Env.contextArgument (Env.getCurrentFunction env) with Some {arg_t; _} -> setTypeMut env arg_t | None -> env )
  | EId name -> (
    match Env.lookVar env name loc with var -> setTypeMut env var.t | exception Error.Errors _ -> env )
  | EMember (e, _) ->
      markExpMutable env e loc
  | EIndex {e; _} ->
      markExpMutable env e loc
  | _ ->
      env

let propagateVariability (env : env) loc (args : Typed.arg list option) (exp_args : exp list) : env =
  match args with
  | None ->
      env
  | Some args ->
      (* Only propagate if the lists have the same length to avoid iter2 failures.
       Length mismatches can happen with external functions or context arguments. *)
      if CCList.length args = CCList.length exp_args then
        CCList.fold_left2
          (fun env (arg : arg) (exp : exp) -> if isConst env arg.t then env else markExpMutable env exp loc)
          env args exp_args
      else env

(* A parameter of a generic call whose argument is typechecked in a second pass *)
type pending_generic_param = PendingArg of arg * Syntax.exp | ReadyParam of Typed.call_param

(* Pairs the parameters of a generic function with the arguments of a call to it *)
let pairGenericParams (generic_func : Typed.generic_function) (args : Syntax.exp list) (loc : Loc.t) :
    (Typed.param_slot * Syntax.exp) list =
  let rec pair slots args acc =
    match (slots, args) with
    | [], [] ->
        Some (CCList.rev acc)
    | slot :: slots, arg :: args ->
        pair slots args ((slot, arg) :: acc)
    | [], _ :: _ | _ :: _, [] ->
        None
  in
  match pair generic_func.params args [] with
  | Some pairs ->
      pairs
  | None ->
      let explicit_count =
        CCList.count (function Typed.SlotGeneric _ -> true | Typed.SlotArg _ -> false) generic_func.params
      in
      let function_count = CCList.length generic_func.args in
      Error.raiseError
        (Printf.sprintf
           "Generic function '%s' expects %d arguments (%d explicit generic parameters + %d function parameters) but \
            got %d"
           generic_func.name (CCList.length generic_func.params) explicit_count function_count (CCList.length args) )
        loc

(* A value of an enumeration. When several enumerations have a value with this name, the
   enumeration is guessed from how the value is used. *)
let enumValue (env : env) (name : string) ((first, others) : Env.enum_values) (loc : Loc.t) : env * exp =
  match others with
  | [] ->
      let env, t = Env.fresh env (C.path_t first.value_loc first.enum_path) in
      (env, {e= EInt first.index; t; loc})
  | _ :: _ -> (
      let values = first :: others in
      let env, t = Env.fresh env (C.unbound loc) in
      let candidates =
        CCList.map (fun (v : Env.enum_value) : Subst.candidate -> {candidate_path= v.enum_path; members= []}) values
      in
      match Subst.guessType env.subst t EnumGuess candidates [] loc with
      | Ok subst ->
          let values = CCList.map (fun (v : Env.enum_value) -> (v.enum_path, v.index)) values in
          ({env with subst}, {e= EEnum {name; values}; t; loc})
      | Error _ ->
          failwith "Internal error in enumValue: a new variable cannot fail to be guessed" )

let rec addContextArg (env : env) instance (f : Env.f) args loc =
  match Env.activeContextArgument env f with
  | None ->
      (env, args)
  | Some callee -> (
      let caller = Env.currentContextArgument env loc in
      let cpath = caller.context_path in
      let fpath = callee.context_path in
      let ctx_t = caller.arg_t in
      let fctx_t = callee.arg_t in
      let is_ctx_mutable = not (isConst env fctx_t) in
      match (Syntax.compare_path cpath fpath, instance) with
      | 0, None ->
          let e = {e= EId context_name; t= fctx_t; loc} in
          let env = if is_ctx_mutable then markExpMutable env e loc else env in
          (env, e :: args)
      | 0, Some _ ->
          let msg =
            Pla.print
              {%pla|This function belongs to the same instance and it must not be called on a different instance.|}
          in
          Error.raiseError msg loc
      (* no instance name provided *)
      | _, None ->
          let number =
            Printf.sprintf "%.2x%.2x"
              (0xFF land Hashtbl.hash (pathString fpath))
              (0xFF land Hashtbl.hash (pathString cpath))
          in
          let rec generateName env =
            let env, n = Env.nextFunctionTick env in
            let name = "inst_" ^ string_of_int n ^ number in
            if checkMemExists env name || Env.checkConstantExists env name then generateName env else (env, name)
          in
          let env, name = generateName env in
          let env = Env.addVar env name fctx_t Env.LocalInst loc in
          let e = {e= EMember ({e= EId context_name; t= ctx_t; loc}, name); loc; t= fctx_t} in
          let env = if is_ctx_mutable then markExpMutable env e loc else env in
          (env, e :: args)
      (* intance without subscripts *)
      | _, Some (name, None) ->
          let env = Env.addVar env name fctx_t Env.LocalInst loc in
          let e = {e= EMember ({e= EId context_name; t= ctx_t; loc}, name); loc; t= fctx_t} in
          let env = if is_ctx_mutable then markExpMutable env e loc else env in
          (env, e :: args)
      (* array of instances *)
      | _, Some (name, Some index) ->
          let env, index = exp ~context:normal_context env index in
          let env = unifyFreshRaise env index.loc (C.int ~loc:Loc.default) index.t in
          let env, t = Env.fresh env (C.array ~loc fctx_t) in
          let env = Env.addVar env name t Env.LocalInst loc in
          let e = {e= EMember ({e= EId context_name; t= ctx_t; loc}, name); loc; t} in
          let e = {e= EIndex {e; index}; loc; t= fctx_t} in
          let env = if is_ctx_mutable then markExpMutable env e loc else env in
          (env, e :: args) )

and call ~(context : Env.expr_context) (env : env) instance path args loc eloc =
  (* First check if this is a generic function *)
  match Env.lookupGeneric env path with
  | Some _ when context.in_constant ->
      Error.raiseError "Generic functions cannot be called in constant expressions" loc
  | Some generic_func ->
      (* This is a generic call - handle instantiation *)
      (* NOTE: Don't process args with exp_list yet - generic_call will handle them *)
      generic_call env instance path generic_func args loc eloc
  | None -> (
    (* Try regular function lookup first *)
    match Env.tryLookFunctionCall env path with
    | _, Some f when context.in_constant && Env.isFunctionActive env f ->
        Error.raiseError "Functions with memory variables cannot be called in constant expressions" loc
    | env, Some f ->
        (* Regular function call *)
        let env, args = exp_list ~context env args in
        let args_t, ret = f.t in
        let env, t = applyFunction env eloc args_t ret args in
        let env = propagateVariability env loc f.args args in
        let env, args = addContextArg env instance f args loc in
        (env, {e= ECall {instance= None; path= f.path; args}; t; loc})
    | env, None -> (
      (* Check if this might be a companion function of a generic *)
      match Env.lookupGenericByCompanion env path with
      | Some _ when context.in_constant ->
          Error.raiseError "Companion functions of generic functions cannot be called in constant expressions" loc
      | Some parent_generic ->
          (* This is a companion call - create EGenCompanionCall for later processing *)
          let env, processed_args = exp_list env args in
          (* For now, we use noreturn as the return type - it will be resolved during instantiation *)
          let env, t = Env.fresh env (C.noreturn loc) in
          let parent_path : path = {id= parent_generic.name; n= path.Syntax.n; loc= path.Syntax.loc} in
          (* Extract just the instance name from the Syntax instance type *)
          let instance_name = Option.map fst instance in
          ( env
          , { e=
                EGenCompanionCall
                  { instance= instance_name
                  ; companion_name= path.Syntax.id
                  ; parent_generic_path= parent_path
                  ; args= processed_args }
            ; t
            ; loc } )
      | None ->
          Env.raiseFunctionNotFound env path loc ) )

and generic_call (env : env) (instance : (string * Syntax.exp option) option) (generic_path : Syntax.path)
    (generic_func : Typed.generic_function) (args : Syntax.exp list) (_ : Loc.t) (eloc : Loc.t) : env * exp =
  let pairs = pairGenericParams generic_func args eloc in
  (* The explicit generic arguments are processed first, in the context of generic arguments
     (which allows function references) *)
  let env, pending =
    CCList.fold_left_map
      (fun env (slot, arg) ->
        match slot with
        | Typed.SlotGeneric param ->
            let env, value = exp ~context:generic_arg_context env arg in
            (env, ReadyParam (Typed.CallGeneric {param; value}))
        | Typed.SlotArg decl ->
            (env, PendingArg (decl, arg)) )
      env pairs
  in
  (* Check each constant generic argument against its declared parameter type. This applies to
     literal (specialized) and variable (non-specialized) arguments alike. A fresh copy of the
     declared type is unified so the generic definition itself is never mutated. *)
  let env =
    CCList.fold_left
      (fun env pending_param ->
        match pending_param with
        | ReadyParam (Typed.CallGeneric {param= Typed.GParamConstant (_, param_type, _); value}) ->
            let (env, _), fresh_param_type = Env.copyType (env, Subst.emptyCopyMapping) param_type in
            unifyRaise env value.loc fresh_param_type value.t
        | ReadyParam (Typed.CallGeneric {param= Typed.GParamType _ | Typed.GParamFunction _; _})
        | ReadyParam (Typed.CallArg _)
        | PendingArg _ ->
            env )
      env pending
  in
  (* Process regular function arguments with normal context *)
  let env, params =
    CCList.fold_left_map
      (fun env pending_param ->
        match pending_param with
        | ReadyParam param ->
            (env, param)
        | PendingArg (arg, e) ->
            let env, value = exp ~context:normal_context env e in
            (env, Typed.CallArg {arg; value}) )
      env pending
  in
  let processed_function_args = Typed.callArgs params in
  (* Create fresh copies of the generic function's argument types for unification. This allows
     the types to be constrained by unification without polluting the original. *)
  let generic_args =
    CCList.filter_map (function Typed.CallArg {arg; _} -> Some arg.t | Typed.CallGeneric _ -> None) params
  in
  let (env, mapping), fresh_arg_types = Env.copyTypes (env, Subst.emptyCopyMapping) generic_args in
  let (env, _), fresh_ret_type = Env.copyType (env, mapping) (snd generic_func.t) in
  (* Unify argument types to constrain the fresh types *)
  let env =
    CCList.fold_left2
      (fun env fresh_t (value : exp) -> match unify env fresh_t value.t with Some env -> env | None -> env)
      env fresh_arg_types processed_function_args
  in
  (* Return type is now constrained through unification (may still be unbound if type depends on *)
  (* context not yet available - that's fine, it will be resolved by further unification) *)
  let env, t = applyFunction env eloc fresh_arg_types fresh_ret_type processed_function_args in
  (* Note: We don't propagate variability here because generic_func.args types haven't been
     marked mutable yet at this point. The mutability is determined LATER during instantiation
     when the body is processed (e.g., m[...] = value marks m mutable). Variability propagation
     happens in process_exp_instantiation after instantiation, using the specialized function's
     args which ARE properly marked as mutable. *)
  (* Return EGenCall - instantiation will happen during post-processing when types are fully resolved *)
  ( env
  , { e=
        EGenCall
          { instance= Option.map fst instance (* Extract just the name *)
          ; generic_path (* Use full path for correct module-qualified lookup *)
          ; params }
    ; t
    ; loc= eloc } )

and exp ?(context = normal_context) (env : env) (e : Syntax.exp) : env * exp =
  match e with
  | {e= SEBool value; loc} ->
      let env, t = Env.fresh env (C.bool ~loc) in
      (env, {e= EBool value; t; loc})
  | {e= SEInt value; loc} ->
      let env, t = Env.fresh env (C.int ~loc) in
      let value =
        match int_of_string_opt value with
        | Some n ->
            n
        | None ->
            Error.raiseError ("The integer '" ^ value ^ "' is out of range") loc
      in
      (env, {e= EInt value; t; loc})
  | {e= SEReal value; loc} ->
      let env, t = Env.fresh env (C.real ~loc) in
      (env, {e= EReal (float_of_string value); t; loc})
  | {e= SEFixed value; loc} ->
      let env, t = Env.fresh env (C.fix16 ~loc) in
      let value = fixedLiteral value in
      checkFixedRange value loc ;
      (env, {e= EFixed value; t; loc})
  | {e= SEString value; loc} ->
      let env, t = Env.fresh env (C.string ~loc) in
      (env, {e= EString value; t; loc})
  | {e= SEGroup e; _} ->
      exp ~context env e
  | {e= SEId name; loc} when not (Syntax.startsUppercase name) -> (
      let name_path : path = {id= name; n= None; loc} in
      match Env.lookupExpressionSymbol env name_path context with
      | env, ExprVariable var ->
          let t = var.t in
          let env, e =
            match var.kind with
            | Val ->
                (Env.countRead env name, {e= EId name; t; loc})
            | Const ->
                let m = Env.getCurrentModule env in
                (env, {e= EConst {id= name; n= Some m.name; loc}; t; loc})
            | Mem _ | Inst ->
                let ctx = Env.getContext env in
                let env, ctx_t = Env.fresh env (C.path_t loc ctx) in
                (env, {e= EMember ({e= EId context_name; t= ctx_t; loc}, name); t; loc})
          in
          (env, e)
      | env, ExprEnum values ->
          enumValue env name values loc
      | env, ExprFunction f ->
          if context.in_generic_arg then
            (* In template argument context, allow function references *)
            let args_t, ret = f.t in
            let env, t = Env.fresh env (C.withConst loc (TEFunction (args_t, ret))) in
            (env, {e= EId name; t; loc}) (* Return function reference *)
          else
            (* In regular context, functions must be called with parentheses *)
            Error.raiseError ("Function '" ^ name ^ "' must be called with parentheses (e.g., '" ^ name ^ "()')") loc
      | _, ExprType _ ->
          (* Types in expression context are not directly supported - treat as error *)
          Error.raiseError
            ("Type '" ^ name ^ "' cannot be used as a value. Use it in variable declarations or type annotations")
            loc
      | _, ExprNotFound ->
          let advice =
            match Env.suggestVariable env name with
            | Some near ->
                Suggest.didYouMean loc near
            | None ->
                Error.advice "Check spelling or ensure it's declared before use"
          in
          Error.raiseError ~code:UnknownName ~advice ("Undefined symbol '" ^ name ^ "'") loc )
  | {e= SEIndex {e; index}; loc} ->
      let env, e = exp ~context env e in
      let env, index = exp ~context env index in
      let env, t = Env.fresh env (C.unbound Loc.default) in
      (* Allow indexing on arrays and lists *)
      let env = unifyFreshRaise env e.loc (C.indexable t) e.t in
      let env = unifyFreshExpRaise env (C.int ~loc:Loc.default) index in
      (* if the type is a builtin (a value) do not unify the constness *)
      let env = if (not context.in_constant) && not (Env.isBuiltinType env t) then unifyConstness env t e.t else env in
      (env, {e= EIndex {e; index}; t; loc})
  | {e= SEArray []; loc} ->
      Error.raiseError "Empty array literal '[]' is not supported. Specify array elements or use array type declaration"
        loc
  | {e= SEArray (h :: t); loc} ->
      let env, h = exp ~context env h in
      let env, t_rev, size =
        CCList.fold_left
          (fun (env, acc, size) e ->
            let env, e = exp ~context env e in
            let env = unifyExpRaise env h.t e in
            (env, e :: acc, size + 1) )
          (env, [], 1) t
      in
      let env, size = Env.fresh env (C.size ~loc size) in
      let env, t = Env.fresh env (C.array ~size h.t) in
      (env, {e= EArray (h :: CCList.rev t_rev); t; loc})
  | {e= SETuple l; loc} ->
      let env, l = exp_list ~context env l in
      let env, t = Env.fresh env (C.tuple ~loc (CCList.map (fun (e : exp) -> e.t) l)) in
      (env, {e= ETuple l; t; loc})
  | {e= SEIf {cond; then_; else_}; loc} ->
      let env, cond = exp ~context env cond in
      let env, then_ = exp ~context env then_ in
      let env, else_ = exp ~context env else_ in
      let t = then_.t in
      let env = unifyFreshExpRaise env (C.bool ~loc) cond in
      let env = unifyExpRaise env then_.t else_ in
      (env, {e= EIf {cond; then_; else_}; t; loc})
  (* we need to add a special case for int() in order to support conversion of enumerations *)
  | {e= SECall {instance= None; path= {id= "int"; n= None; _} as path; args= [arg] as args}; loc}
    when not context.in_constant -> (
      let env, arg = exp ~context env arg in
      match arg with
      | {e= EInt n; loc; _} ->
          let env, t = Env.fresh env (C.int ~loc) in
          (env, {e= EInt n; t; loc})
      | {e= EEnum _; loc; _} ->
          (* The enumeration is decided by the other uses of the value *)
          let env, t = Env.fresh env (C.int ~loc) in
          (env, {e= ECall {instance= None; path; args= [arg]}; t; loc})
      | {loc= arg_loc; t; _} -> (
        (* A value whose type is an enumeration *)
        match (resolve env t).tx with
        | TEId tpath when Env.isEnum env tpath ->
            let env, t = Env.fresh env (C.int ~loc:arg_loc) in
            (env, {e= ECall {instance= None; path; args= [arg]}; t; loc= arg_loc})
        | _ ->
            call ~context env None path args loc e.loc ) )
  | {e= SECall {instance; path; args}; loc} ->
      call ~context env instance path args loc e.loc
  | {e= SEOp (op, e1, e2); loc} ->
      let env, e1 = exp ~context env e1 in
      let env, e2 = exp ~context env e2 in
      let () = checkOrderedOperands env op e1 e2 loc in
      let env, f = if context.in_constant then Env.lookOperatorInModule env op else Env.lookOperator env op in
      let args_t, ret = f.t in
      let operands = [e1; e2] in
      let env, t = applyFunction ~hint:(operandsHint operands) env e.loc args_t ret operands in
      (env, {e= EOp (op, e1, e2); t; loc})
  | {e= SEUnOp (op, e); loc} ->
      let env, e =
        match (op, e) with
        (* The smallest value is only valid with its sign *)
        | "-", {e= SEFixed value; loc} ->
            let value = fixedLiteral value in
            let env, t = Env.fresh env (C.fix16 ~loc) in
            checkFixedRange (-.value) loc ;
            (env, {e= EFixed value; t; loc})
        | _ ->
            exp ~context env e
      in
      let env, f =
        if context.in_constant then Env.lookOperatorInModule env ("u" ^ op) else Env.lookOperator env ("u" ^ op)
      in
      let args_t, ret = f.t in
      let env, t = applyFunction env e.loc args_t ret [e] in
      (env, {e= EUnOp (op, e); t; loc})
  | {e= SEMember (e1, m); loc} -> (
    (* First, try to interpret this as an enum reference if e1 is an SEId or SEEnum *)
    match e1 with
    | {e= SEId module_name; _} when Syntax.startsUppercase module_name -> (
        (* First check if this is a module name - try module-qualified access *)
        let const_path = Syntax.{id= m; n= Some module_name; loc} in
        let env, results = Env.lookupPath env const_path in
        match results with
        | _ :: _ -> (
          (* Found something in module - check what it is *)
          match Env.findVar results with
          | Some var when var.kind = Const ->
              let t = var.t in
              (env, {e= EConst const_path; t; loc})
          | Some var ->
              Error.raiseError
                ( "Found '" ^ module_name ^ "." ^ m ^ "' but it's not a constant (it's a "
                ^ ( match var.kind with
                  | Val ->
                      "variable"
                  | Mem _ ->
                      "memory"
                  | Inst ->
                      "instance"
                  | Const ->
                      "constant" )
                ^ ")" )
                loc
          | None -> (
            (* Check for function or enum *)
            match Env.findFunction results with
            | Some _ ->
                Error.raiseError
                  ( "'" ^ module_name ^ "." ^ m ^ "' is a function, not a constant. Use function call syntax: "
                  ^ module_name ^ "." ^ m ^ "(args)" )
                  loc
            | None -> (
              match Env.findEnum results with
              | Some values ->
                  enumValue env m values loc
              | None ->
                  Error.raiseError
                    ("Found '" ^ module_name ^ "." ^ m ^ "' but it's not a constant, function, or enum")
                    loc ) ) )
        | [] ->
            (* Module not found - check if it's an actual module name or just not found *)
            Error.raiseError
              ("Module '" ^ module_name ^ "' not found. Check that the module is included or spelled correctly")
              loc )
    | _ -> (
        (* For non-SEId expressions, use normal member access *)
        let env, e1 = exp ~context env e1 in
        match (resolve env e1.t).tx with
        | TEId path -> (
          match Env.lookType env path loc with
          | {path; descr= Record members; _} -> (
            match Map.find m members with
            | None ->
                Error.raiseError ("The field '" ^ m ^ "' is not part of the type '" ^ pathString path ^ "'") loc
            | Some {t; _} ->
                let env, t = Env.refreshConstness env t in
                (* if the type is a builtin (a value) do not unify the constness *)
                let env =
                  if (not context.in_constant) && not (Env.isBuiltinType env t) then unifyConstness env t e1.t else env
                in
                (env, {e= EMember (e1, m); t; loc}) )
          | _ ->
              let t = Pla.print (printType env e1.t) in
              let e = Pla.print (Typed.print_exp e1) in
              Error.raiseError
                ("The expression '" ^ e ^ "' of type '" ^ t ^ "' does not have a member '" ^ m ^ "'.")
                loc )
        | TEUnbound _ when not context.in_constant ->
            let env, t = useGuessedMember env ~read:true e1.t e1.loc m loc in
            (env, {e= EMember (e1, m); t; loc})
        | _ ->
            let t = Pla.print (printType env e1.t) in
            let e = Pla.print (Typed.print_exp e1) in
            Error.raiseError ("The expression '" ^ e ^ "' of type '" ^ t ^ "' does not have a member '" ^ m ^ "'.") loc
        ) )
  | {e= SEId id; loc} -> (
      (* This case handles uppercase identifiers (enum constructors) *)
      let id_path : path = {id; n= None; loc} in
      match Env.lookupExpressionSymbol env id_path context with
      | env, ExprEnum values ->
          enumValue env id values loc
      | _, ExprNotFound ->
          Error.raiseError ("Undefined symbol '" ^ id ^ "'. Check spelling or ensure it's declared before use") loc
      (* Only names starting with an uppercase letter reach this point: they are read as
         enumeration values, so whatever this one does resolve to cannot be used here. *)
      | _, ((ExprVariable _ | ExprFunction _ | ExprType _) as symbol) ->
          let kind = match symbol with ExprFunction _ -> "a function" | ExprType _ -> "a type" | _ -> "a variable" in
          Error.raiseError
            ( "'" ^ id ^ "' is " ^ kind
            ^ ", but a name that starts with an uppercase letter is read as an enumeration value. Rename it to '"
            ^ String.uncapitalize_ascii id ^ "' or use a module-qualified enumeration value like 'MyModule.Value'." )
            loc )
  | {e= SERecord {path= None; elems}; loc} ->
      anonymousRecord ~context env elems loc
  | {e= SERecord {path= Some path; elems}; loc} -> (
      let t = Env.lookType env path loc in
      match t with
      | {descr= Record members; _} ->
          let env, elems_rev =
            CCList.fold_left
              (fun (env, acc) (id, v) ->
                let env, v = exp ~context env v in
                let id, id_loc =
                  match id with
                  | Syntax.{id; n= None; loc} ->
                      (id, loc)
                  | {loc; _} ->
                      Error.raiseError ("The name '" ^ pathString id ^ "' is not a valid member of a data type.") loc
                in
                match Env.Map.find id members with
                | None ->
                    Error.raiseError ("The name '" ^ id ^ "' does not belong to type '" ^ pathString path ^ "'.") id_loc
                | Some var ->
                    let env = unifyRaise env v.loc var.t v.t in
                    (env, (id, v) :: acc) )
              (env, []) elems
          in
          let elems = CCList.sort (fun (id1, _) (id2, _) -> String.compare id1 id2) elems_rev in
          let () = checkRecordMembers (Env.Map.fold (fun name _ acc -> name :: acc) [] members) elems loc in
          let env, record_t = Env.fresh env (C.path_t loc t.path) in
          (env, {e= ERecord {elems}; t= record_t; loc})
      | _ ->
          Error.raiseError ("The path '" ^ pathString path ^ "' is not a type.") loc )
  | {e= SETypeIntrinsic (intrinsic_name, _); loc} when context.in_constant ->
      Error.raiseError ("The type intrinsic '" ^ intrinsic_name ^ "' cannot be used in constant expressions") loc
  | {e= SETypeIntrinsic (intrinsic_name, type_param); loc} ->
      (* Type intrinsics - convert to typed representation *)
      (* The type is unbound here and will be resolved during generic instantiation *)
      let intrinsic =
        match intrinsic_name with
        | "typedefault" ->
            Typed.TypeDefault
        | "typemax" ->
            Typed.TypeMax
        | "typemin" ->
            Typed.TypeMin
        | _ ->
            Error.raiseError ("Unknown type intrinsic: " ^ intrinsic_name) loc
      in
      (* Type is unbound - will be resolved during generic specialization *)
      let env, t = Env.fresh env (C.unbound loc) in
      (env, {e= ETypeIntrinsic {intrinsic; type_param}; t; loc})

(* Every member of a record value has to be given once. [elems] are sorted by name. *)
and checkRecordMembers (members : string list) (elems : (string * exp) list) (loc : Loc.t) : unit =
  let names = CCList.map fst elems in
  let () =
    match CCList.find_opt (fun (id, _) -> CCList.count (String.equal id) names > 1) elems with
    | Some (id, (v : exp)) ->
        Error.raiseError ("The member '" ^ id ^ "' is given more than once.") v.loc
    | None ->
        ()
  in
  match CCList.filter (fun member -> not (CCList.mem ~eq:String.equal member names)) members with
  | [] ->
      ()
  | missing ->
      let missing = CCList.sort String.compare missing in
      let plural = match missing with [_] -> "member " | _ -> "members " in
      Error.raiseError ("No value was given for the " ^ plural ^ quotedNames missing ^ ".") loc

(* A record without the name of its type. The type is guessed among the records that have exactly
   the given members. *)
and anonymousRecord ~(context : Env.expr_context) (env : env) (elems : (Syntax.path * Syntax.exp) list) (loc : Loc.t) :
    env * exp =
  let env, elems =
    CCList.fold_left_map
      (fun env ((id : Syntax.path), v) ->
        match id with
        | {id; n= None; _} ->
            let env, v = exp ~context env v in
            (env, (id, v))
        | {loc; _} ->
            Error.raiseError ("The name '" ^ pathString id ^ "' is not a valid member of a data type.") loc )
      env elems
  in
  let elems = CCList.sort (fun (id1, _) (id2, _) -> String.compare id1 id2) elems in
  let names = CCList.map fst elems in
  let () = checkRecordMembers names elems loc in
  let hasExactly members =
    Env.Map.fold (fun name _ acc -> name :: acc) [] members
    |> CCList.sort String.compare |> CCList.equal String.equal names
  in
  let env, t = Env.fresh env (C.unbound loc) in
  let uses = CCList.map (fun (name, (v : exp)) : Subst.member_use -> {name; t= v.t; owner= t; read= false}) elems in
  match Env.recordCandidates env hasExactly with
  | [] ->
      Error.raiseError ("No record type has exactly the members " ^ quotedNames names ^ ".") loc
  | candidates -> (
    match Subst.guessType env.subst t RecordGuess candidates uses loc with
    | Ok subst ->
        ({env with subst}, {e= ERecord {elems}; t; loc})
    | Error (NoRecordType members) ->
        Error.raiseError (noRecordTypeMessage members) loc
    | Error (Mismatch | NoCommonAlternative _) ->
        Error.raiseError (noRecordTypeMessage names) loc )

and exp_list ?(context = normal_context) (env : env) (l : Syntax.exp list) : env * exp list =
  let env, rev_l =
    CCList.fold_left
      (fun (env, acc) e ->
        let env, e = exp ~context env e in
        (env, e :: acc) )
      (env, []) l
  in
  (env, CCList.rev rev_l)

and lexp ?(const = false) (env : env) (e : Syntax.lexp) : env * lexp =
  match e with
  | {l= SLWild; loc} ->
      let env, t = Env.fresh env (C.noreturn loc) in
      (env, {l= LWild; t; loc})
  | {l= SLId name; loc} ->
      let var = Env.lookVar env name loc in
      let t = var.t in
      let env = if const then env else setTypeMut env t in
      let env, e =
        match var.kind with
        | Val ->
            (Env.markAssigned env name loc, {l= LId name; t; loc})
        | Mem _ | Inst ->
            let ctx = Env.getContext env in
            let env, ctx_t = Env.fresh env (C.path_t loc ctx) in
            (env, {l= LMember ({l= LId context_name; t= ctx_t; loc}, name); t; loc})
        | Const ->
            Error.raiseError ("Cannot assign to constant '" ^ name ^ "'. Constants are read-only after declaration") loc
      in
      (env, e)
  | {l= SLGroup e; _} ->
      lexp ~const env e
  | {l= SLTuple elems; loc} ->
      let env, elems =
        CCList.fold_left
          (fun (env, acc) e ->
            let env, e = lexp ~const env e in
            (env, e :: acc) )
          (env, []) (CCList.rev elems)
      in
      let t_elems = CCList.map (fun (e : lexp) -> e.t) elems in
      let env, t = Env.fresh env (C.tuple ~loc t_elems) in
      (env, {l= LTuple elems; t; loc})
  | {l= SLIndex {e; index}; loc} ->
      let env = countPartialWrite env e in
      let env, e = lexp ~const env e in
      let env, index = exp env index in
      let env, t = Env.fresh env (C.unbound loc) in
      let env = unifyFreshExpRaise env (C.int ~loc) index in
      let env = unifyFreshRaise env e.loc (C.array ~loc t) e.t in
      (env, {l= LIndex {e; index}; t; loc})
  | {l= SLMember (e, m); loc} -> (
      let env = countPartialWrite env e in
      let env, e = lexp ~const env e in
      match (resolve env e.t).tx with
      | TEId path -> (
        match Env.lookType env path loc with
        | {path; descr= Record members; _} -> (
          match Map.find m members with
          | None ->
              Error.raiseError ("The field '" ^ m ^ "' is not part of the type '" ^ pathString path ^ "'") loc
          | Some {t; _} ->
              let env, t = Env.refreshConstness env t in
              (* if the type is a builtin (a value) do not unify the constness *)
              let t = if not (Env.isBuiltinType env t) then {t with const= e.t.const} else t in
              (env, {l= LMember (e, m); t; loc}) )
        | _ ->
            let t = Pla.print (printType env e.t) in
            let e = Pla.print (Typed.print_lexp e) in
            Error.raiseError ("The expression '" ^ e ^ "' of type '" ^ t ^ "' does not have a member '" ^ m ^ "'.") loc
        )
      | TEUnbound _ ->
          let env, t = useGuessedMember env ~read:false e.t e.loc m loc in
          (env, {l= LMember (e, m); t; loc})
      | _ ->
          let t = Pla.print (printType env e.t) in
          let e = Pla.print (Typed.print_lexp e) in
          Error.raiseError ("The expression '" ^ e ^ "' of type '" ^ t ^ "' does not have a member '" ^ m ^ "'.") loc )

and markInitialized (env : env) (e : dexp) : env =
  match e.d with
  | DId (name, _) ->
      Env.markInitialized env name
  | DTuple elems ->
      CCList.fold_left markInitialized env elems
  | DWild ->
      env

(* Counts the write of an element or member of a variable, which only matters for the ones that
   refer to another value *)
and countPartialWrite (env : env) (e : Syntax.lexp) : env =
  match e.l with
  | SLId name ->
      Env.countPartialWrite env name
  | SLGroup e ->
      countPartialWrite env e
  | SLWild | SLMember _ | SLIndex _ | SLTuple _ ->
      env

and dexp (env : env) (e : Syntax.dexp) (kind : Env.local_kind) : env * dexp =
  match e with
  | {d= SDWild; loc} ->
      let env, t = Env.fresh env (C.noreturn loc) in
      (env, {d= DWild; t; loc})
  | {d= SDTuple l; loc} ->
      let env, l =
        CCList.fold_left
          (fun (env, acc) e ->
            let env, e = dexp env e kind in
            (env, e :: acc) )
          (env, []) (CCList.rev l)
      in
      let env, t = Env.fresh env (C.tuple ~loc (CCList.map (fun (e : dexp) -> e.t) l)) in
      (env, {d= DTuple l; t; loc})
  | {d= SDGroup e; _} ->
      dexp env e kind
  | {d= SDTyped (e, t); _} ->
      let env, e = dexp env e kind in
      let env, t = type_in_f env t in
      let env = unifyRaise ~bind:true env e.loc t e.t in
      (env, e)
  | {d= SDId (name, dims); loc} ->
      let env, t = Env.fresh env (declaredType loc dims) in
      let env = Env.addVar env name t kind loc in
      (env, {d= DId (name, dims); t; loc})

let rec dexp_to_lexp (d : Syntax.dexp) : Syntax.lexp =
  let loc = d.loc in
  match d.d with
  | SDTuple l ->
      let l = CCList.map dexp_to_lexp l in
      {l= SLTuple l; loc}
  | SDWild ->
      {l= SLWild; loc}
  | SDId (name, _) ->
      {l= SLId name; loc}
  | SDGroup e ->
      dexp_to_lexp e
  | SDTyped (e, _) ->
      dexp_to_lexp e

let stmt_block (stmts : stmt list) = match stmts with [s] -> s | _ -> {s= StmtBlock stmts; loc= Loc.default}

let makeIterWhile (env : env) name id_loc value body loc : env * Syntax.stmt =
  let env, tick = Env.nextFunctionTick env in
  let itname = name ^ "__" ^ string_of_int tick in
  let env = Env.addLoopCounter env ~counter:itname ~written:name in
  let open Syntax in
  let int_type = {t= STId {id= "int"; n= None; loc= id_loc}; loc} in
  let dlhs = {d= SDTyped ({d= SDId (itname, None); loc= id_loc}, int_type); loc= id_loc} in
  let lhs = {l= SLId itname; loc= id_loc} in
  let rhs = {e= SEId itname; loc= id_loc} in
  let decl = {s= SStmtVal (dlhs, Some {e= SEInt "0"; loc}); loc} in
  let incr = {s= SStmtBind (lhs, {e= SEOp ("+", rhs, {e= SEInt "1"; loc}); loc}); loc} in
  let new_body = Syntax.ReaplaceId.inStmt [(name, itname)] {s= SStmtBlock [body; incr]; loc} in
  let cond = {e= SEOp ("<", rhs, value); loc} in
  let while_s = {s= SStmtWhile (cond, new_body); loc} in
  (env, {s= SStmtBlock [decl; while_s]; loc})

let makeIfOfMatch env e first_case other_cases =
  let rec makeComparison (e : Syntax.exp) (p : Syntax.pattern) =
    let makeEq e1 e2 = Syntax.{e= SEOp ("==", e1, e2); loc= e1.loc} in
    let makeAnd e1 e2 = Syntax.{e= SEOp ("&&", e1, e2); loc= e1.loc} in
    match (e, p) with
    | _, {p= SPWild; loc} ->
        Syntax.{e= SEBool true; loc}
    | {e= SEGroup e; _}, _ ->
        makeComparison e p
    | e, {p= SPGroup p; _} ->
        makeComparison e p
    | {e= SETuple elems; _}, {p= SPTuple patterns; loc} ->
        if CCList.length elems = CCList.length patterns then
          let conds = CCList.map2 (fun e p -> makeComparison e p) elems patterns in
          CCList.fold_right makeAnd conds Syntax.{e= SEBool true; loc}
        else
          let msg =
            "The pattern cannot be matched with the input expression because it has different number of elements."
          in
          let loc = Loc.mergeList Loc.default @@ CCList.map (fun (p : Syntax.pattern) -> p.loc) patterns in
          Error.raiseError msg loc
    | {e= SETuple _; _}, {loc; _} ->
        let msg =
          "The pattern cannot be matched with the input expression because it has different number of elements."
        in
        Error.raiseError msg loc
    | _, {p= SPTuple patterns; _} ->
        let loc = Loc.mergeList Loc.default @@ CCList.map (fun (p : Syntax.pattern) -> p.loc) patterns in
        let msg =
          "The pattern cannot be matched with the input expression because it has different number of elements."
        in
        Error.raiseError msg loc
    | _, {p= SPBool b; loc} ->
        makeEq e Syntax.{e= SEBool b; loc}
    | _, {p= SPInt i; loc} ->
        makeEq e Syntax.{e= SEInt i; loc}
    | _, {p= SPReal f; loc} ->
        makeEq e Syntax.{e= SEReal f; loc}
    | _, {p= SPFixed f; loc} ->
        makeEq e Syntax.{e= SEFixed f; loc}
    | _, {p= SPString s; loc} ->
        makeEq e Syntax.{e= SEString s; loc}
    | _, {p= SPId id; loc} -> (
        (* Handle enum constructor and constant patterns *)
        let id_path : path = {id; n= None; loc} in
        (* Only a function creates fresh variables when it is found, and functions are rejected *)
        match snd (Env.lookupExpressionSymbol env id_path normal_context) with
        | ExprEnum _ ->
            (* Enum constructor: compare with the enum value itself *)
            makeEq e Syntax.{e= SEId id; loc}
        | ExprVariable var when var.kind = Const ->
            (* Constant: create a constant reference for comparison *)
            makeEq e Syntax.{e= SEId id; loc}
        | _ ->
            Error.raiseError ("Pattern '" ^ id ^ "' is not a valid enum constructor or constant") loc )
    | _, {p= SPMember ({p= SPId module_name; _}, variant_name); loc} -> (
        (* Handle qualified enum constructor patterns like Button.Push *)
        let id_path : path = {id= variant_name; n= Some module_name; loc} in
        match snd (Env.lookupExpressionSymbol env id_path normal_context) with
        | ExprEnum _ ->
            makeEq e Syntax.{e= SEMember (Syntax.{e= SEId module_name; loc}, variant_name); loc}
        | _ ->
            Error.raiseError ("Pattern '" ^ module_name ^ "." ^ variant_name ^ "' is not a valid enum constructor") loc
        )
    | _, {p= SPMember _; loc} ->
        Error.raiseError "Invalid qualified pattern. Only Module.Variant patterns are supported" loc
  in
  let makeCase (p, case) else_ =
    let cond = makeComparison e p in
    Syntax.{s= SStmtIf (cond, case, else_); loc= cond.loc}
  in
  let rec chain case rest =
    match rest with [] -> makeCase case None | next :: rest -> makeCase case (Some (chain next rest))
  in
  chain first_case other_cases

let resolveTypeIntrinsicInline = Typed.resolveTypeIntrinsicInline

let resolveTypeIntrinsicsInExp = Typed.resolveTypeIntrinsicsInExp

let resolveTypeIntrinsicsInStmt = Typed.resolveTypeIntrinsicsInStmt

let substituteConstantsInStmt = Typed.substituteConstantsInStmt

(* Type substitution version of stmt for processing specialized function bodies *)
let rec stmt_with_type_substitution (env : env) (type_substitution_map : (string * type_) list) (return : type_)
    (s : Syntax.stmt) : env * stmt list =
  (* Use a modified dexp function that substitutes concrete types for generic parameters *)
  let rec dexp_with_substitution env dexp kind =
    match dexp with
    | {Syntax.d= Syntax.SDTuple l; loc} ->
        (* Processed from the last element, like [dexp], but kept in source order *)
        let env, l_rev =
          CCList.fold_left_map
            (fun env e ->
              let env, e = dexp_with_substitution env e kind in
              (env, e) )
            env (CCList.rev l)
        in
        let l = CCList.rev l_rev in
        let env, t = Env.fresh env (C.tuple ~loc (CCList.map (fun (e : dexp) -> e.t) l)) in
        (env, {d= DTuple l; t; loc})
    | {Syntax.d= Syntax.SDGroup e; _} ->
        dexp_with_substitution env e kind
    | {Syntax.d= Syntax.SDTyped (e, t); _} ->
        let env, e = dexp_with_substitution env e kind in
        let env, t = type_in_m_with_substitution env type_substitution_map t in
        let env = unifyRaise ~bind:true env e.loc t e.t in
        (env, e)
    | {Syntax.d= Syntax.SDId (name, dims); loc} ->
        let env, t = Env.fresh env (declaredType loc dims) in
        let env = Env.addVar env name t kind loc in
        (env, {d= DId (name, dims); t; loc})
    | {Syntax.d= Syntax.SDWild; loc} ->
        let env, t = Env.fresh env (C.noreturn loc) in
        (env, {d= DWild; t; loc})
  in
  (* Use the same stmt function but with our type-substituting dexp *)
  let env, stmts = stmt_generic env dexp_with_substitution return s in
  (* Resolve any type intrinsics in the resulting statements *)
  let resolved_map = CCList.map (fun (name, t) -> (name, Subst.zonk env.subst t)) type_substitution_map in
  let stmts = CCList.map (resolveTypeIntrinsicsInStmt resolved_map) stmts in
  (env, stmts)

and type_in_m_with_substitution (env : env) (type_substitution_map : (string * type_) list) (t : Syntax.type_) :
    env * type_ =
  match t with
  | {t= STUnbound; loc} ->
      Env.fresh env (C.unbound loc)
  | {t= STGenericType id; loc} -> (
    (* Generic type parameter - substitute with concrete type *)
    match CCList.assoc_opt ~eq:String.equal id type_substitution_map with
    | Some concrete_type ->
        (env, concrete_type)
    | None ->
        Error.raiseError (Printf.sprintf "Generic type parameter '%s' has no concrete type binding" id) loc )
  | {t= STId path; loc} -> (
    match path with
    | {id; n= None; _} -> (
      (* Check if this is a generic type parameter that should be substituted *)
      match CCList.assoc_opt ~eq:String.equal id type_substitution_map with
      | Some concrete_type ->
          (env, concrete_type)
      | None ->
          (* Regular type lookup *)
          let found = Env.lookType env path loc in
          Env.fresh env (C.path_t loc found.path) )
    | _ ->
        (* Module qualified path - regular lookup *)
        let found = Env.lookType env path loc in
        Env.fresh env (C.path_t loc found.path) )
  | {t= STSize n; loc} ->
      let () =
        if n = 0 then
          let msg = "Empty arrays are not supported" in
          Error.raiseError msg loc
      in
      Env.fresh env (C.size ~loc n)
  | {t= STComposed ("array", [_]); loc} ->
      raiseMissingArraySize loc
  | {t= STComposed (name, l); loc} ->
      let env, l = CCList.fold_left_map (fun env t -> type_in_m_with_substitution env type_substitution_map t) env l in
      Env.fresh env (C.withConst loc (TEComposed (name, l)))

(* Generic-aware version of stmt for processing generic function bodies *)
and stmt_with_generics (env : env) (generic_params : string list) (return : type_) (s : Syntax.stmt) : env * stmt list =
  (* Use a modified dexp function that uses generic-aware type resolution *)
  let rec dexp_generic env dexp kind =
    match dexp with
    | {Syntax.d= Syntax.SDTuple l; loc} ->
        (* Processed from the last element, like [dexp], but kept in source order *)
        let env, l_rev =
          CCList.fold_left_map
            (fun env e ->
              let env, e = dexp_generic env e kind in
              (env, e) )
            env (CCList.rev l)
        in
        let l = CCList.rev l_rev in
        let env, t = Env.fresh env (C.tuple ~loc (CCList.map (fun (e : dexp) -> e.t) l)) in
        (env, {d= DTuple l; t; loc})
    | {Syntax.d= Syntax.SDGroup e; _} ->
        dexp_generic env e kind
    | {Syntax.d= Syntax.SDTyped (e, t); _} ->
        let env, e = dexp_generic env e kind in
        let env, t = type_in_m_with_generics env generic_params t in
        let env = unifyRaise ~bind:true env e.loc t e.t in
        (env, e)
    | {Syntax.d= Syntax.SDId (name, dims); loc} ->
        let env, t = Env.fresh env (declaredType loc dims) in
        let env = Env.addVar env name t kind loc in
        (env, {d= DId (name, dims); t; loc})
    | {Syntax.d= Syntax.SDWild; loc} ->
        let env, t = Env.fresh env (C.noreturn loc) in
        (env, {d= DWild; t; loc})
  in
  (* Use the same stmt function but with our generic-aware dexp *)
  stmt_generic env dexp_generic return s

(* Checks a statement and continues with the next one if it has an error. The conditions of the
   compound statements are recovered separately from the statements inside them. *)
and stmt_generic (env : env) (dexp_func : env -> Syntax.dexp -> Env.local_kind -> env * dexp) (return : type_)
    (s : Syntax.stmt) : env * stmt list =
  match s.s with
  | SStmtVal _ | SStmtMem _ | SStmtBind _ | SStmtReturn _ -> (
    match skipUnknown env s (fun env -> checked_stmt env dexp_func return s) with
    | env, Some stmts ->
        (env, stmts)
    | env, None ->
        (declareUnknown env dexp_func s, []) )
  | SStmtError | SStmtBlock _ | SStmtIf _ | SStmtWhile _ | SStmtIter _ | SStmtMatch _ ->
      checked_stmt env dexp_func return s

(* Runs the check of a statement, unless it uses names that are unknown because of other error *)
and skipUnknown : 'a. env -> Syntax.stmt -> (env -> env * 'a) -> env * 'a option =
 fun env s check ->
  if Env.isAnyUnknown env (fun () -> Mentions.inStmt s) then (Env.setIncomplete env true, None)
  else Env.attempt env check

(* Registers the variables of a statement that was not checked. The ones that have a known type can
   still be used. *)
and declareUnknown (env : env) (dexp_func : env -> Syntax.dexp -> Env.local_kind -> env * dexp) (s : Syntax.stmt) : env
    =
  let rec isAnnotated (d : Syntax.dexp) =
    match d.d with
    | SDTyped _ | SDWild ->
        true
    | SDGroup d ->
        isAnnotated d
    | SDTuple elems ->
        CCList.for_all isAnnotated elems
    | SDId _ ->
        false
  in
  let declare (d : Syntax.dexp) kind =
    let unknown () = Env.addUnknownVariables env (CCList.map fst (Mentions.declaredNames d)) in
    if isAnnotated d then match dexp_func env d kind with env, _ -> env | exception Error.Errors _ -> unknown ()
    else unknown ()
  in
  let hasKnownType name =
    match Env.lookVar env name s.loc with var -> isKnownType env var.t | exception Error.Errors _ -> false
  in
  match s.s with
  | SStmtVal (d, _) ->
      declare d LocalVal
  | SStmtMem (d, _, tags) ->
      declare d (LocalMem tags)
  | SStmtBind (l, _) ->
      Env.addUnknownVariables env (CCList.filter (fun name -> not (hasKnownType name)) (Mentions.writtenNames l))
  | SStmtError | SStmtBlock _ | SStmtReturn _ | SStmtIf _ | SStmtWhile _ | SStmtIter _ | SStmtMatch _ ->
      env

(* Checks the condition of a compound statement. When it is wrong, the statement is replaced by a
   block, so that the statements inside it are still checked. *)
and condition (env : env) (s : Syntax.stmt) (cond : Syntax.exp) : env * exp option =
  skipUnknown env s (fun env ->
      let env, cond = exp env cond in
      (unifyFreshExpRaise env (C.bool ~loc:cond.loc) cond, cond) )

and checked_stmt (env : env) (dexp_func : env -> Syntax.dexp -> Env.local_kind -> env * dexp) (return : type_)
    (s : Syntax.stmt) : env * stmt list =
  match s with
  | {s= SStmtError; _} ->
      (env, [])
  | {s= SStmtBlock stmts; loc} ->
      let env, stmts = Env.withScope env (fun env -> stmt_list_generic env dexp_func return stmts) in
      (env, [{s= StmtBlock stmts; loc}])
  | {s= SStmtVal (lhs, None); loc} ->
      let env, lhs = dexp_func env lhs LocalVal in
      (env, [{s= StmtVal lhs; loc}])
  | {s= SStmtVal (lhs, Some rhs); loc} ->
      let env, dlhs = dexp_func env lhs LocalVal in
      let env = markInitialized env dlhs in
      let env, lhs = lexp ~const:true env (dexp_to_lexp lhs) in
      let env, rhs = exp env rhs in
      let env = unifyRaise ~bind:true env lhs.loc dlhs.t lhs.t in
      let env = unifyExpRaise ~bind:true env dlhs.t rhs in
      (env, [{s= StmtVal dlhs; loc}; {s= StmtBind (lhs, rhs); loc}])
  | {s= SStmtMem (lhs, None, tags); loc} ->
      let env, lhs = dexp_func env lhs (LocalMem tags) in
      (env, [{s= StmtMem (lhs, tags); loc}])
  | {s= SStmtMem (lhs, Some rhs, tags); loc} ->
      let env, dlhs = dexp_func env lhs (LocalMem tags) in
      let env, lhs = lexp env (dexp_to_lexp lhs) in
      let env, rhs = exp env rhs in
      let env = unifyExpRaise ~bind:true env lhs.t rhs in
      (env, [{s= StmtMem (dlhs, tags); loc}; {s= StmtBind (lhs, rhs); loc}])
  (* The remaining statements have no declaration of their own, so they are handled exactly like
     in [stmt], recursing through [stmt_generic] so that any nested declaration keeps using the
     generic-aware [dexp_func]. *)
  | {s= SStmtBind (lhs, rhs); loc} ->
      let env, lhs = lexp env lhs in
      let env, rhs = exp env rhs in
      let env = unifyExpRaise ~bind:true env lhs.t rhs in
      (env, [{s= StmtBind (lhs, rhs); loc}])
  | {s= SStmtReturn e; loc} ->
      let env, e = exp env e in
      let env = unifyExpRaise env return e in
      (env, [{s= StmtReturn e; loc}])
  | {s= SStmtIf (cond, then_, else_); loc} ->
      let env, cond = condition env s cond in
      let env, then_ = stmt_generic env dexp_func return then_ in
      let env, else_ =
        match else_ with
        | None ->
            (env, None)
        | Some else_ ->
            let env, else_ = stmt_generic env dexp_func return else_ in
            (env, Some (stmt_block else_))
      in
      let stmts =
        match cond with
        | Some cond ->
            [{s= StmtIf (cond, stmt_block then_, else_); loc}]
        | None ->
            then_ @ Option.to_list else_
      in
      (env, stmts)
  | {s= SStmtWhile (cond, body); loc} ->
      let env, cond = condition env s cond in
      let env, body = stmt_generic env dexp_func return body in
      let stmts = match cond with Some cond -> [{s= StmtWhile (cond, stmt_block body); loc}] | None -> body in
      (env, stmts)
  | {s= SStmtIter {id= name, id_loc; value; body}; loc} ->
      let env, while_s = makeIterWhile env name id_loc value body loc in
      stmt_generic env dexp_func return while_s
  | {s= SStmtMatch {e; first_case; other_cases}; _} -> (
      let env, if_stmt = Env.attempt env (fun env -> (env, makeIfOfMatch env e first_case other_cases)) in
      match if_stmt with Some if_stmt -> stmt_generic env dexp_func return if_stmt | None -> (env, []) )

and stmt_list_generic (env : env) (dexp_func : env -> Syntax.dexp -> Env.local_kind -> env * dexp) (return : type_)
    (stmts : Syntax.stmt list) : env * stmt list =
  CCList.fold_left_map (fun env s -> stmt_generic env dexp_func return s) env stmts
  |> fun (env, nested_lists) -> (env, CCList.flatten nested_lists)

(* The statements of regular functions are checked like the generic bodies, with the regular
   declarations *)
let rec stmt (env : env) (return : type_) (s : Syntax.stmt) : env * stmt list = stmt_generic env dexp return s

and stmt_opt env return s =
  match s with
  | None ->
      (env, None)
  | Some s ->
      let env, s = stmt env return s in
      (env, Some (stmt_block s))

and stmt_list env return l =
  let env, l_rev =
    CCList.fold_left
      (fun (env, acc) s ->
        let env, s = stmt env return s in
        (env, s :: acc) )
      (env, []) l
  in
  (env, CCList.flatten (CCList.rev l_rev))

let addGeneratedFunctions tags name next =
  if Ptags.has tags "wave" then
    let code = Pla.print {%pla|fun <#name#s>_samples() : int @[placeholder] {}|} in
    let def = Parse.parseFunctionDecl code in
    Some {def with next}
  else if Ptags.has tags "wavetable" then
    let samples = Pla.print {%pla|fun <#name#s>_samples() : int @[placeholder] {}|} in
    let code1 = Pla.print {%pla|fun <#name#s>_raw_c0(i:int) : real @[placeholder] {}|} in
    let code2 = Pla.print {%pla|fun <#name#s>_raw_c1(i:int) : real @[placeholder] {}|} in
    let samples = Parse.parseFunctionDecl samples in
    let def1 = Parse.parseFunctionDecl code1 in
    let def2 = Parse.parseFunctionDecl code2 in
    Some {def1 with next= Some {def2 with next= Some {samples with next}}}
  else next

let getOptType (env : env) loc (t : Syntax.type_ option) : env * type_ =
  match t with None -> Env.fresh env (C.unbound loc) | Some t -> type_in_c env t

let getReturnType (env : env) (t : Syntax.type_ option) : env * type_ option =
  match t with
  | None ->
      (env, None)
  | Some t ->
      let env, t = type_in_c env t in
      (env, Some t)

let convertArguments (env : env) (args : Syntax.arg list) : env * arg list =
  let convert env (name, t, loc) =
    let env, t = getOptType env loc t in
    (env, {name; t; loc})
  in
  CCList.fold_left_map convert env args

(* Convert arguments using a pre-created generic type mapping *)
let convertArgumentWithGenericMapping (env : env) (generic_type_map : (string * type_) list)
    ((name, t, loc) : Syntax.arg) : env * arg =
  let env, t =
    match t with
    | None ->
        Env.fresh env (C.unbound loc)
    | Some t ->
        type_in_m_with_generic_mapping env generic_type_map t
  in
  (env, {name; t; loc})

let registerMultiReturnMem (env : env) name t loc =
  let _, ret = t in
  match resolve env ret with
  | {tx= TEComposed ("tuple", elems); _} ->
      let names = CCList.mapi (fun i t -> (pathString name ^ "_ret_" ^ string_of_int i, t)) elems in
      CCList.fold_left (fun env (name, t) -> Env.addReturnVar env name t loc) env names
  | _ ->
      env

let isRoot (args : Args.args) path =
  let s_path = Pla.print (Syntax.print_path path) in
  CCList.mem s_path args.roots

(* When generating Pure Data externals, the tagged functions are the objects of the
   library: they are roots without needing the -root flag. *)
let isPdRoot (args : Args.args) tags =
  match args.template with
  | Some "pd" ->
      Ptags.has tags "pdtilde" || Ptags.has tags "pd" || Ptags.has tags "pdmessage"
  | Some _ | None ->
      false

let customInitializer (env : env) tags name = if Ptags.has tags "init" then Env.addCustomInitFunction env name else env

(* The type the return statements of a function are checked against: the declared one, so that a
   mismatch is reported at the return statement, or a placeholder inferred from them *)
let bodyReturnType (env : env) (specified_ret : type_ option) (loc : Loc.t) : env * type_ =
  match specified_ret with Some t -> (env, t) | None -> Env.fresh env (C.noreturn loc)

let reportReturnTypeMismatch (env : env) is_placeholder loc (specified_ret : type_ option) (body : Syntax.stmt)
    (ret : type_) : env =
  match (specified_ret, Subst.boundTo env.subst ret) with
  | None, None ->
      (* The return type is only bound by the return statements: a function without them returns
         unit. Fixing it here prevents the first caller from turning it into a function of any
         type. *)
      unifyFreshRaise env loc (C.unit ~loc) ret
  | None, Some _ ->
      env
  | Some t, _ ->
      (* A placeholder function has no body to return from, and a unit function has nothing to return *)
      let returns_unit = match (resolve env t).tx with TEId {id= "unit"; n= None; _} -> true | _ -> false in
      if (not is_placeholder) && (not returns_unit) && not (Returns.contains body) then
        let t = Pla.print (printType env t) in
        Error.raiseError ("This function is expected to have type '" ^ t ^ "' but nothing was returned.") loc
      else env

(* The arguments of a function with an empty body are dictated by its callers, like the 'noteOn'
   handler required by the templates, so they are not reported when unused *)
let isStub (body : Syntax.stmt) : bool = match body.s with SStmtBlock [] -> true | _ -> false

(* Whether the type of the function does not depend on its body *)
let hasCompleteSignature (def : Syntax.function_def) : bool =
  Option.is_some def.t && CCList.for_all (fun (_, t, _) -> Option.is_some t) def.args

(* Checks the body of a function. If a part of it was not checked, the function is unknown unless its
   type is completely declared. *)
let function_body (env : env) (ret : type_) (def : Syntax.function_def) (specified_ret : type_ option) : env * stmt list
    =
  let outer_incomplete = Env.isIncomplete env in
  let env, body = stmt (Env.setIncomplete env false) ret def.body in
  let incomplete = Env.isIncomplete env in
  let env = if incomplete && not (hasCompleteSignature def) then Env.addUnknownDeclarations env [def.name] else env in
  let is_placeholder = Ptags.has def.tags "placeholder" in
  let checkReturn env =
    let env = reportReturnTypeMismatch env is_placeholder def.loc specified_ret def.body ret in
    Returns.check env ret def.body def.loc ; (env, ())
  in
  let env = if incomplete then env else fst (Env.attempt env checkReturn) in
  (Env.setIncomplete env (outer_incomplete || Env.isIncomplete env), body)

(* The result of checking the arguments and the body of a function *)
type checked_function = {env: env; path: path; args: arg list; t: fun_type; body: stmt list}

let checkFunction (env : env) (def : Syntax.function_def) (args : Syntax.arg list) : checked_function =
  let env, specified_ret = getReturnType env def.t in
  let env, ret = bodyReturnType env specified_ret def.loc in
  let env, args = convertArguments env args in
  let env, path, t = Env.enterFunction env def.name args ret def.loc in
  let env, body = function_body env ret def specified_ret in
  {env; path; args; t; body}

(* {1 Wrong use of an argument}

   The type of an argument that is not declared is the one of its first use, so when that use is the wrong
   one, all the others are reported. If declaring the argument with other type leaves a single error, that
   is the one to correct. *)

let errorsIn (start : env) (checked : checked_function) : Error.t list =
  match (start.recovery, checked.env.recovery) with
  | Some before, Some after ->
      Recovery.errorsSince before after
  | (Some _ | None), _ ->
      []

(* The other notes are removed, since they refer to the type that was tried and not to the code *)
let withOnlyNote (note : Error.note) (error : Error.t) : Error.t =
  match error with
  | PointedError (loc, problem) ->
      PointedError (loc, {problem with notes= [note]})
  | SimpleError _ ->
      error

let isTypeMismatch (error : Error.t) : bool =
  match error with PointedError (_, {code= TypeMismatch; _}) -> true | PointedError _ | SimpleError _ -> false

let countUnknownVariables (env : env) : int =
  match env.recovery with Some r -> Recovery.Set.cardinal r.variables | None -> 0

let canSuggest (env : env) : bool = Option.fold ~none:false ~some:Recovery.canSuggest env.recovery

let alternative_types = ["real"; "int"; "fix16"; "bool"]

(* The arguments with one of the undeclared ones given each of the alternative types *)
let alternativeArguments (args : Syntax.arg list) : (string * string * Syntax.arg list) list =
  let declare name type_name (arg : Syntax.arg) : Syntax.arg =
    match arg with
    | arg_name, None, loc when String.equal arg_name name ->
        (name, Some {t= STId {id= type_name; n= None; loc}; loc}, loc)
    | _ ->
        arg
  in
  let undeclared = CCList.filter_map (fun (name, t, _) -> if Option.is_none t then Some name else None) args in
  CCList.product
    (fun name type_name -> (name, type_name, CCList.map (declare name type_name) args))
    undeclared alternative_types

(* Checking a statement with unknown variables is skipped, so an alternative that makes more variables
   unknown could only be hiding the errors *)
let blameWrongUse (start : env) (def : Syntax.function_def) (checked : checked_function) : checked_function =
  let try_alternative first_error (name, type_name, args) =
    let alternative = checkFunction start def args in
    match (errorsIn start alternative, first_error, alternative.env.recovery) with
    | [error], Error.PointedError (note_loc, _), Some recovery
      when isTypeMismatch error && countUnknownVariables alternative.env <= countUnknownVariables checked.env ->
        let note =
          Printf.sprintf "This is the only error if '%s' is '%s', the type that is needed here." name type_name
        in
        let error = withOnlyNote {note_loc; note} error in
        let recovery = Recovery.replaceLast recovery error in
        Some {alternative with env= {alternative.env with recovery= Some recovery}}
    | _ ->
        None
  in
  match CCList.rev (errorsIn start checked) with
  | first_error :: _ :: _ as errors when CCList.for_all isTypeMismatch errors && canSuggest start ->
      Option.value ~default:checked (CCList.find_map (try_alternative first_error) (alternativeArguments def.args))
  | _ ->
      checked

let rec function_def (iargs : Args.args) (env : env) (def : Syntax.function_def) : env * (function_def * stmt) =
  let {env; path; args; t; body} = blameWrongUse env def (checkFunction env def def.args) in
  let env = if isStub def.body then env else Env.reportUnusedArguments env in
  let env = Env.exitFunction env in
  let next = addGeneratedFunctions def.tags def.name def.next in
  let env, next = function_def_opt iargs env next in
  let env, _ = Env.attempt env (fun env -> (registerMultiReturnMem env path t def.loc, ())) in
  let env = customInitializer env def.tags path in
  let is_root = isRoot iargs path || isPdRoot iargs def.tags in
  (env, ({name= path; args; t; loc= def.loc; tags= def.tags; next; is_root}, stmt_block body))

and function_def_opt (iargs : Args.args) (env : env) def_opt =
  match def_opt with
  | None ->
      (env, None)
  | Some def -> (
      let checkCompanion env =
        let env = Env.addAliasToContext env def.name def.loc in
        function_def iargs env def
      in
      let unknown env = Env.addUnknownDeclarations (Env.setIncomplete env true) (Mentions.functionNames def) in
      if Env.isAnyUnknown env (fun () -> Mentions.inSignature def.args def.t) then (unknown env, None)
      else
        match Env.attempt env checkCompanion with
        | env, Some def_body ->
            (env, Some def_body)
        | env, None ->
            (unknown env, None) )

(* Marks the arguments listed in the tag @[mutable] as mutable or constant *)
let applyMutableTag (env : env) (args : Typed.arg list) (tags : Typed.tag list) : env =
  match Ptags.getArguments tags "mutable" with
  | None ->
      env
  | Some [] ->
      env
  | Some vars ->
      CCList.fold_left
        (fun env (arg : arg) ->
          match CCList.find_opt (fun (n, _, _) -> String.compare n arg.name = 0) vars with
          | Some (_, {g= TagBool mut; _}, _) ->
              {env with subst= Subst.setConst env.subst arg.t (not mut)}
          | _ ->
              env )
        env args

let ext_function (iargs : Args.args) (env : env) (def : Syntax.ext_def) : env * function_def =
  let env, ret = getOptType env def.loc def.t in
  let env, args = convertArguments env def.args in
  let env = applyMutableTag env args def.tags in
  let env, path, t = Env.enterFunction env def.name args ret def.loc in
  let env = Env.exitFunction env in
  let next = addGeneratedFunctions def.tags def.name None in
  let env, next = function_def_opt iargs env next in
  (env, {name= path; args; t; loc= def.loc; tags= def.tags; next; is_root= false})

let getContextArgument (env : env) (path : path) loc : env * arg option =
  match Env.getCurrentContext env with
  | Some context when not (Map.is_empty (Env.contextMembers env context)) -> (
      let m = Env.getCurrentModule env in
      let f =
        match Map.find path.id m.functions with
        | Some f ->
            f
        | None ->
            failwith "getContextArgument: function not found"
      in
      match Env.contextArgument f with
      | Some {arg_t; _} ->
          let members = Env.contextMembers env context in
          let env = Env.Map.fold (fun _ (var : var) env -> unifyConstness env arg_t var.t) env members in
          (env, Some {name= context_name; t= arg_t; loc})
      | None ->
          (env, None) )
  | Some _ | None ->
      (env, None)

let insertContextArgument (env : env) (def : function_def) : env * function_def =
  (* Check if the function already has a _ctx argument *)
  let already_has_ctx = match def.args with {name; _} :: _ when String.equal name context_name -> true | _ -> false in
  if already_has_ctx then (env, def)
  else
    match getContextArgument env def.name def.loc with
    | env, None ->
        (env, def)
    | env, Some arg ->
        let rec loop (next : (function_def * stmt) option) : (function_def * stmt) option =
          match next with
          | Some (def, body) ->
              let next = loop def.next in
              Some ({def with args= arg :: def.args; next}, body)
          | None ->
              None
        in
        let next = loop def.next in
        (env, {def with args= arg :: def.args; next})

(* ========== Context of calls within a function chain ========== *)

(* A function of a chain (a function and its companions) that has a context *)
type chain_function =
  { chain_path: path
  ; chain_ctx_t: type_ (* The type of its context argument *)
  ; chain_arity: int (* The number of arguments without the context *) }

(* A call to a function of the same chain (itself or a companion) that is checked before the
   chain declares its state gets no context argument: the context is empty at that point. Once
   the chain has a context, these calls receive the caller's context, like the calls checked
   afterwards. Such a call is recognized by having one argument less than the function. *)
let rec contextForChainCallsInExp (env : env) (chain : chain_function list) (caller_ctx_t : type_) (e : exp) : env * exp
    =
  let env, e = foldMapExpChildren (fun env e -> contextForChainCallsInExp env chain caller_ctx_t e) env e in
  match e.e with
  | ECall {instance; path; args} -> (
      let is_callee (f : chain_function) = Syntax.compare_path f.chain_path path = 0 in
      match CCList.find_opt is_callee chain with
      | Some callee when CCList.length args = callee.chain_arity ->
          (* The callee was checked before the state existed, so it normally does not write the
             context; the mutability is still propagated like in [addContextArg] *)
          let env = if isConst env callee.chain_ctx_t then env else setTypeMut env caller_ctx_t in
          let ctx_e = {e= EId context_name; t= callee.chain_ctx_t; loc= e.loc} in
          (env, {e with e= ECall {instance; path; args= ctx_e :: args}})
      | Some _ | None ->
          (env, e) )
  | _ ->
      (env, e)

let rec contextForChainCallsInLexp (env : env) (chain : chain_function list) (caller_ctx_t : type_) (l : lexp) :
    env * lexp =
  foldMapLexpChildren
    ~exp:(fun env e -> contextForChainCallsInExp env chain caller_ctx_t e)
    ~lexp:(fun env l -> contextForChainCallsInLexp env chain caller_ctx_t l)
    env l

let rec contextForChainCallsInStmt (env : env) (chain : chain_function list) (caller_ctx_t : type_) (s : stmt) :
    env * stmt =
  foldMapStmtChildren
    ~exp:(fun env e -> contextForChainCallsInExp env chain caller_ctx_t e)
    ~lexp:(fun env l -> contextForChainCallsInLexp env chain caller_ctx_t l)
    ~stmt:(fun env s -> contextForChainCallsInStmt env chain caller_ctx_t s)
    env s

(* The context argument of a function that has one *)
let contextArgType (def : function_def) : type_ option =
  match def.args with {name; t; _} :: _ when String.equal name context_name -> Some t | _ -> None

(* Passes the context to the calls within a function chain that were checked before the chain
   declared its state (see [contextForChainCallsInExp]) *)
let addContextToChainCalls (env : env) ((def, body) : function_def * stmt) : env * (function_def * stmt) =
  let rec chainOf (def : function_def) =
    let rest = match def.next with Some (next, _) -> chainOf next | None -> [] in
    match contextArgType def with
    | Some chain_ctx_t ->
        {chain_path= def.name; chain_ctx_t; chain_arity= CCList.length def.args - 1} :: rest
    | None ->
        rest
  in
  let chain = chainOf def in
  let rec fix env (def, body) =
    let env, body =
      match contextArgType def with
      | Some caller_ctx_t ->
          contextForChainCallsInStmt env chain caller_ctx_t body
      | None ->
          (env, body)
    in
    let env, next =
      match def.next with
      | Some next ->
          let env, next = fix env next in
          (env, Some next)
      | None ->
          (env, None)
    in
    (env, ({def with next}, body))
  in
  if CCList.is_empty chain then (env, (def, body)) else fix env (def, body)

(* A constant declaration only names one value, so the parenthesized and annotated forms are
   unwrapped to reach the identifier that gives the constant its name and dimensions. *)
let rec constantDecl (d : Syntax.dexp) : (string * int option) option =
  match d.d with
  | SDId (name, dims) ->
      Some (name, dims)
  | SDGroup e | SDTyped (e, _) ->
      constantDecl e
  | SDWild | SDTuple _ ->
      None

let rec top_dexp (env : env) (d : Syntax.dexp) =
  match d with
  | {d= SDId (name, dims); loc} ->
      let env, t = Env.fresh env (declaredType loc dims) in
      (*let env = Env.addVar env name t kind loc in*)
      (env, {d= DId (name, dims); t; loc})
  | {d= SDGroup e; _} ->
      top_dexp env e
  | {d= SDTyped (e, t); _} ->
      let env, e = top_dexp env e in
      let env, t = type_in_m env t in
      let env = unifyRaise ~bind:true env e.loc t e.t in
      (env, e)
  | {d= SDWild; loc} ->
      Error.raiseError "A constant needs a name." loc
  | {d= SDTuple _; loc} ->
      Error.raiseError "A constant can only declare one value." loc

let convert_generic_param (env : env) (param : Syntax.generic_param) : env * Typed.generic_param =
  match param with
  | Syntax.GParamFunction (name, type_opt) ->
      (* Validate function parameter name *)
      if String.length name = 0 then Error.raiseError "Generic function parameter name cannot be empty" Loc.default ;
      (* For function templates, we'll determine the actual type during instantiation *)
      (* The type_opt can be used as a constraint later *)
      let env, converted_type =
        match type_opt with
        | None ->
            (env, None)
        | Some t ->
            let env, t' = type_in_m env t in
            (* Validate that the constraint type is actually a function type *)
            ( match (resolve env t').tx with
            | TEFunction (_, _) ->
                ()
            | _ ->
                Error.raiseError
                  (Printf.sprintf "Generic function parameter '%s' type constraint must be a function type, got %s" name
                     (Pla.print (printType env t')) )
                  Loc.default ) ;
            (* Store the constraint type, but actual function type determined at instantiation *)
            (env, Some t')
      in
      (env, Typed.GParamFunction (name, converted_type))
  | Syntax.GParamType name ->
      (* Validate type parameter name *)
      if String.length name = 0 then Error.raiseError "Template type parameter name cannot be empty" Loc.default ;
      (env, Typed.GParamType name)
  | Syntax.GParamConstant (name, type_expr, loc) ->
      (* Validate constant parameter name *)
      if String.length name = 0 then Error.raiseError "Generic constant parameter name cannot be empty" Loc.default ;
      let env, converted_type = type_in_m env type_expr in
      (* Validate that the type is a valid constant type (allow unbound for inference) *)
      ( match (resolve env converted_type).tx with
      | TEId {id= "int" | "real" | "bool" | "string"; _} ->
          ()
      | TEUnbound _ ->
          () (* Allow unbound types - will be inferred from call site *)
      | _ ->
          Error.raiseError
            (Printf.sprintf "Generic constant parameter '%s' must have type int, real, bool, or string, got %s" name
               (Pla.print (printType env converted_type)) )
            loc ) ;
      (env, Typed.GParamConstant (name, converted_type, loc))

let create_generic_function (env : env) (def : Syntax.function_def) : env * Typed.generic_function =
  (* Validate generic function has generic parameters *)
  if CCList.length def.generic_params = 0 then
    Error.raiseError (Printf.sprintf "Function '%s' marked as template but has no generic parameters" def.name) def.loc ;
  (* Check for duplicate generic parameter names *)
  let param_names =
    CCList.map
      (function
        | Syntax.GParamFunction (name, _) ->
            name
        | Syntax.GParamType name ->
            name
        | Syntax.GParamConstant (name, _, _) ->
            name )
      def.generic_params
  in
  let unique_names = CCList.sort_uniq ~cmp:String.compare param_names in
  if CCList.length unique_names <> CCList.length param_names then
    Error.raiseError (Printf.sprintf "Generic function '%s' has duplicate generic parameter names" def.name) def.loc ;
  (* Note: Type parameter names like 'a can have the same base name as function arguments
     like 'a' since they are in separate namespaces (type vs value). *)
  (* Extract just the type parameter names for context *)
  let type_param_names =
    CCList.filter_map (function Syntax.GParamType name -> Some name | _ -> None) def.generic_params
  in
  (* Create a shared mapping from type parameter names to unbound types *)
  (* This ensures all occurrences of the same parameter use the same unbound type *)
  let env, generic_type_map = createGenericTypeMapping env type_param_names def.loc in
  let convertParam env = function
    | Syntax.SlotArg arg ->
        let env, arg = convertArgumentWithGenericMapping env generic_type_map arg in
        (env, Typed.SlotArg arg)
    | Syntax.SlotGeneric param ->
        let env, param = convert_generic_param env param in
        (env, Typed.SlotGeneric param)
  in
  let env, params = CCList.fold_left_map convertParam env def.params in
  let args = CCList.filter_map (function Typed.SlotArg arg -> Some arg | Typed.SlotGeneric _ -> None) params in
  (* Process return type with the same generic type mapping *)
  let env, inferred_ret =
    match def.t with
    | Some ret_type ->
        type_in_m_with_generic_mapping env generic_type_map ret_type
    | None ->
        Env.fresh env (C.noreturn def.loc)
  in
  (* Create function type from regular arguments only (exclude template params) *)
  let arg_types = CCList.map (fun (arg : Typed.arg) -> arg.t) args in
  (* Capture the type index at definition time - this ensures specialized types appear near the generic's position *)
  let env, type_index = Env.nextTypeIndex env in
  ( env
  , { name= def.name
    ; args
    ; params
    ; t= (arg_types, inferred_ret)
    ; type_param_map= generic_type_map
    ; body= def.body
    ; next= def.next
    ; loc= def.loc
    ; tags= def.tags
    ; type_index } )

let has_generic_params (def : Syntax.function_def) : bool = not (CCList.is_empty def.generic_params)

(* Arguments declared as arrays without size, like [array(real)], make the function generic on the
   size of each of them, so every call instantiates a specialization for the sizes it passes. *)

(* Replaces the size of each unsized array in the type with [size n loc], where [n] counts the
   unsized arrays found so far *)
let rec sizeUnsizedArrays (size : int -> Loc.t -> Syntax.type_) (n : int) (t : Syntax.type_) : int * Syntax.type_ =
  match t.t with
  | STComposed ("array", [elem]) ->
      let n, elem = sizeUnsizedArrays size n elem in
      (n + 1, {t with t= STComposed ("array", [elem; size n t.loc])})
  | STComposed (name, l) ->
      let n, l = CCList.fold_left_map (sizeUnsizedArrays size) n l in
      (n, {t with t= STComposed (name, l)})
  | STUnbound | STSize _ | STId _ | STGenericType _ ->
      (n, t)

(* Sizes the unsized arrays in the arguments of the function. Returns how many were found. The
   parser puts the same arguments, in the same order, in [args] and in the [SlotArg]s of [params], so
   numbering both lists independently gives every argument the same size in both. *)
let sizeArgs (size : int -> Loc.t -> Syntax.type_) (def : Syntax.function_def) : int * Syntax.function_def =
  let sizeArg n ((name, t, loc) : Syntax.arg) : int * Syntax.arg =
    match t with
    | None ->
        (n, (name, None, loc))
    | Some t ->
        let n, t = sizeUnsizedArrays size n t in
        (n, (name, Some t, loc))
  in
  let sizeParam n = function
    | Syntax.SlotArg arg ->
        let n, arg = sizeArg n arg in
        (n, Syntax.SlotArg arg)
    | Syntax.SlotGeneric _ as slot ->
        (n, slot)
  in
  let count, args = CCList.fold_left_map sizeArg 0 def.args in
  let _, params = CCList.fold_left_map sizeParam 0 def.params in
  (count, {def with args; params})

(* The function with the unknown sizes left to inference. Used to check the body of a function
   that is otherwise only typechecked when a call instantiates it. *)
let rec withInferredArraySizes (def : Syntax.function_def) : Syntax.function_def =
  let _, def = sizeArgs (fun _ loc -> {t= STUnbound; loc}) def in
  {def with next= Option.map withInferredArraySizes def.next}

(* The '#' cannot appear in an identifier, so the names do not collide with the ones in the code *)
let arraySizeParamName (n : int) : string = "size#" ^ string_of_int n

(* The function generic on the unknown sizes of its arguments. The companion functions, which have
   no generic parameters of their own, leave their sizes to inference. *)
let withGenericArraySizes (def : Syntax.function_def) : Syntax.function_def =
  let count, def = sizeArgs (fun n loc -> {t= STGenericType (arraySizeParamName n); loc}) def in
  let size_params = CCList.init count (fun n -> Syntax.GParamType (arraySizeParamName n)) in
  let next = Option.map withInferredArraySizes def.next in
  {def with generic_params= def.generic_params @ size_params; next}

let hasUnsizedArrayArgs (def : Syntax.function_def) : bool =
  let count, _ = sizeArgs (fun _ loc -> {t= STUnbound; loc}) def in
  count > 0

(* An external function has no body to specialize, so its arrays need a size. Reports the first
   array without one. *)
let rejectUnsizedExternalArgs (def : Syntax.ext_def) : unit =
  let reject _ loc =
    Error.raiseError
      "The array arguments of an external function need a size. Use 'array(type, size)' format (e.g., 'array(real, \
       10)')"
      loc
  in
  let check ((_, t, _) : Syntax.arg) = Option.iter (fun t -> ignore (sizeUnsizedArrays reject 0 t)) t in
  CCList.iter check def.args

(* Typechecks the function as a regular one, with the unknown sizes left to inference, so the errors
   and warnings of its body are reported even when no call instantiates it. Only the warnings
   and the state of the recovery are kept: the specializations are typechecked again when
   instantiated. *)
let checkSizeGenericBody (iargs : Args.args) (env : env) (def : Syntax.function_def) : env =
  let checked = Env.createContextForFunction env def.name def.loc in
  let checked, _ = function_def iargs checked (withInferredArraySizes def) in
  {env with warnings= checked.warnings; recovery= checked.recovery}

let rec top_stmt (iargs : Args.args) (env : env) (s : Syntax.top_stmt) : env * top_stmt list =
  match s with
  | {top= STopError; _} ->
      failwith "Parser error"
  | {top= STopFunction def; loc} when hasUnsizedArrayArgs def ->
      let env = if has_generic_params def then env else checkSizeGenericBody iargs env def in
      if Env.isIncomplete env then (Env.addUnknownDeclarations env (Mentions.functionNames def), [])
      else top_stmt iargs env {top= STopFunction (withGenericArraySizes def); loc}
  | {top= STopFunction def; loc} when has_generic_params def ->
      (* Store generic function and emit placeholder to mark where specializations go *)
      let env, generic_func = create_generic_function env def in
      let env = Env.addGeneric env generic_func in
      (env, [{top= TopGenericPlaceholder def.name; loc}])
  | {top= STopFunction def; _} ->
      let env = Env.createContextForFunction env def.name def.loc in
      let env, (def, body) = function_def iargs env def in
      if Env.isIncomplete env then (Env.exitContext env, [])
      else
        let env, def = insertContextArgument env def in
        let env, (def, body) = addContextToChainCalls env (def, body) in
        let env = Env.exitContext env in
        (env, [{top= TopFunction (def, body); loc= def.loc}])
  | {top= STopExternal (def, link_name); _} ->
      rejectUnsizedExternalArgs def ;
      let env = Env.createContextForExternal env in
      let env, def = ext_function iargs env def in
      let env = Env.exitContext env in
      (env, [{top= TopExternal (def, link_name); loc= def.loc}])
  | {top= STopType {name; members}; loc} ->
      let convertMember env (name, t, tags, loc) =
        let env, t = type_in_m env t in
        (env, (name, t, tags, loc))
      in
      let env, members = CCList.fold_left_map convertMember env members in
      let members = CCList.sort (fun (n1, _, _, _) (n2, _, _, _) -> compare n1 n2) members in
      let env = Env.addType env name members loc in
      let m = Env.getCurrentModule env in
      let path = Env.getPath m name loc in
      (env, [{top= TopType {path; members}; loc}])
  | {top= STopEnum {name; members}; loc} ->
      let env = Env.addEnum env name members loc in
      let m = Env.getCurrentModule env in
      let path = Env.getPath m name loc in
      (env, [{top= TopEnum {path; members}; loc}])
  | {top= STopConstant (d, e); loc} -> (
    match constantDecl d with
    | None ->
        let env, _ = top_dexp env d in
        (env, [])
    | Some (name, dim) ->
        let env, d = top_dexp env d in
        let env, e = exp ~context:constant_context env e in
        let env = unifyRaise env e.loc d.t e.t in
        let m = Env.getCurrentModule env in
        let path = Env.getPath m name loc in
        let env = Env.addConstant env name d.t loc in
        (env, [{top= TopConstant (path, dim, d.t, e, None); loc}]) )

(* Checks a declaration and continues with the next one if it has an error *)
let declaration (iargs : Args.args) (env : env) (s : Syntax.top_stmt) : env * top_stmt list =
  let env = Env.startDeclaration env in
  let unknown env = (Env.addUnknownDeclarations env (Mentions.declaredBy s), []) in
  if Env.isAnyUnknown env (fun () -> Mentions.inDeclaration s) then unknown env
  else
    match Env.attempt env (fun env -> top_stmt iargs env s) with
    | env, Some stmts ->
        (env, stmts)
    | env, None ->
        unknown env

let top_stmt_list (iargs : Args.args) (env : env) (s : Syntax.top_stmt list) : env * top_stmt list =
  let env = Env.setDeclarations env s in
  let env = Env.addWarnings env (CCList.concat_map Lint.checkDeclaration s) in
  let env, rev_groups =
    CCList.fold_left
      (fun (env, acc) s ->
        let env, stmt_list = declaration iargs env s in
        (env, stmt_list :: acc) )
      (env, []) s
  in
  (* Return the statements in source order *)
  (env, CCList.concat (CCList.rev rev_groups))

let getTypesFromModule m =
  Map.fold
    (fun _ t s ->
      match t.descr with
      | Record members when Map.is_empty members ->
          s
      | Record _ ->
          t :: s
      | Alias _ ->
          t :: s
      | Simple | Enum _ ->
          s )
    [] m.Env.types

let createTypes (env : env) =
  let types =
    Map.fold
      (fun _ m s ->
        let types = getTypesFromModule m in
        types @ s )
      [] env.modules
  in
  (* sort the types *)
  let types =
    types
    |> CCList.filter (fun (t : Env.t) -> t.generated)
    |> CCList.sort (fun (a : Env.t) b -> compare a.index b.index)
  in
  CCList.map
    (fun (t : Env.t) ->
      match t.descr with
      | Record members ->
          let members = Map.fold (fun _ (var : Env.var) s -> (var.name, var.t, var.tags, var.loc) :: s) [] members in
          let members = CCList.sort (fun (n1, _, _, _) (n2, _, _, _) -> compare n1 n2) members in
          {top= TopType {path= t.path; members}; loc= t.loc}
      | Alias (path, alias_of) ->
          {top= TopAlias {path; alias_of}; loc= t.loc}
      | Enum _ | Simple ->
          failwith "There should not be other than records here" )
    types

module Set = Set.Make (struct
  type t = path

  let compare = Syntax.compare_path
end)

let rec createExistingTypeSet stmts : Set.t =
  match stmts with
  | [] ->
      Set.empty
  | {top= TopType {path; _}; _} :: t ->
      Set.add path (createExistingTypeSet t)
  | _ :: t ->
      createExistingTypeSet t

let removeExistingTypes set types =
  let f s = match s with {top= TopType {path; _}; _} when Set.mem path set -> false | _ -> true in
  CCList.filter f types

let guessFailureError (failure : Subst.guess_failure) : Error.t =
  match failure with
  | AmbiguousType {kind= RecordGuess; candidates; loc} ->
      let names = quotedNames (CCList.map Env.pathString candidates) in
      Error.makeError
        ( "The type of this value cannot be decided: it can be any of the record types " ^ names
        ^ ". Add a type annotation." )
        loc
  | AmbiguousType {kind= EnumGuess; candidates; loc} ->
      let names = quotedNames (CCList.map Env.pathString candidates) in
      Error.makeError
        ( "The enumeration of this value cannot be decided: it can belong to any of " ^ names
        ^ ". Add a type annotation." )
        loc
  | UndeterminedRecord {members; loc} ->
      Error.makeError (noRecordTypeMessage members) loc

(* Decides the types of the values that were guessed from the members used on them. It is done once
   the whole program is typechecked, since the uses that follow a function can decide the types of
   its arguments. *)
let resolveRecordGuesses (env : env) : env =
  match Subst.resolveGuesses env.subst with
  | subst, [] ->
      {env with subst}
  | _, failures ->
      raise (Error.Errors (CCList.map guessFailureError failures))

(* Instantiate the elaborator with the pieces of the typechecker it needs *)
module Elab = Elaboration.Make (struct
  let unify env t1 t2 = unify env t1 t2

  let unifyRaise ?bind env loc t1 t2 = unifyRaise ?bind env loc t1 t2

  let function_def_opt = function_def_opt

  let registerMultiReturnMem = registerMultiReturnMem

  let stmt_with_type_substitution = stmt_with_type_substitution

  let insertContextArgument = insertContextArgument

  let propagateVariability = propagateVariability
end)

(* Typechecks and elaborates a single file against an already-elaborated environment.
   Used to evaluate expressions (e.g. -eval) in the context of an existing program:
   generic calls reuse the specializations the program already created. *)
let typecheck_single (iargs : Args.args) (env : env) (h : Parse.parsed_file) : env * top_stmt list =
  let set = createExistingTypeSet (createTypes env) in
  let env = Env.enterModule env h.name in
  let env, stmt = top_stmt_list iargs env h.stmts in
  let env = Env.exitModule env in
  let env = resolveRecordGuesses env in
  let env, stmt = Elab.elaborate ~reuse_existing:true iargs env [(h.name, stmt)] in
  let env = Env.zonk env in
  let stmt = Subst.zonkProgram env.subst stmt in
  let types = removeExistingTypes set (createTypes env) in
  (env, stmt @ types)

(* Type checking only - does NOT elaborate generics.
   Returns typed AST with EGenCall nodes preserved.
   Caller should call Elaboration.elaborate before code generation. *)
let extensionOfString (s : string) : Env.extension option =
  match s with "vcv-prototype" -> Some Env.VCVPrototype | _ -> None

let getExtensions (args : Args.args) : Env.extension list =
  (* Implicit extensions from template selection *)
  let implicit =
    match (args.code, args.template) with Args.LuaCode, Some "vcv-prototype" -> [Env.VCVPrototype] | _ -> []
  in
  (* Explicit extensions from -extension flags *)
  let explicit = CCList.filter_map extensionOfString args.extensions in
  (* Deduplicate *)
  CCList.sort_uniq ~cmp:compare (implicit @ explicit)

(* Raises the errors found so far. The stages that follow need a program without errors, so they stop at
   the first one. *)
let stopRecovery (env : env) : env =
  match Option.map Recovery.errors env.recovery with
  | None | Some [] ->
      {env with recovery= None}
  | Some errors ->
      raise (Error.Errors errors)

let typecheck (iargs : Args.args) (parsed : Parse.parsed_file list) : env * (string * top_stmt list) list =
  let extensions = getExtensions iargs in
  let env, module_stmts =
    CCList.fold_left
      (fun (env, acc) (h : Parse.parsed_file) ->
        let env = Env.enterModule env h.name in
        let env, stmt = top_stmt_list iargs env h.stmts in
        let env = Env.exitModule env in
        (env, (h.name, stmt) :: acc) )
      ({(Env.empty ~extensions ()) with recovery= Some Recovery.start}, [])
      parsed
  in
  let env = stopRecovery env in
  let env = resolveRecordGuesses env in
  let module_stmts = CCList.rev module_stmts in
  Tablecheck.check env.subst iargs.includes module_stmts ;
  UnitTest.check env.subst (CCList.concat_map snd module_stmts) ;
  let index_warnings = CCList.concat_map (fun (_, stmts) -> Lint.checkIndices env.subst stmts) module_stmts in
  (Env.addWarnings env index_warnings, module_stmts)

(* Type checking with elaboration - for backwards compatibility.
   This is equivalent to calling typecheck followed by Elab.elaborate. *)
let typecheck_and_elaborate (iargs : Args.args) (parsed : Parse.parsed_file list) : env * top_stmt list =
  let env, module_stmts = Util.Profile.time "Typechecking: infer" (fun () -> typecheck iargs parsed) in
  let env, elaborated = Util.Profile.time "Typechecking: elaborate" (fun () -> Elab.elaborate iargs env module_stmts) in
  let env = Util.Profile.time "Typechecking: resolve env" (fun () -> Env.zonk env) in
  let elaborated =
    Util.Profile.time "Typechecking: resolve program" (fun () -> Subst.zonkProgram env.subst elaborated)
  in
  (* Checked again to include the specializations of the generic functions *)
  let env = Env.addWarnings env (Lint.checkIndices env.subst elaborated) in
  let env = Env.addWarnings env (Util.Profile.time "Typechecking: ranges" (fun () -> Ranges.check elaborated)) in
  let types = createTypes env in
  (env, types @ elaborated)
