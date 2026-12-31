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

type target = Header | Tables | Implementation

let threshold = 4

type state = {args: Util.Args.args; prefixed: string Util.Maps.Map.t (* name -> prefixed name *)}

let isSmall stmts =
  let rec loop size stmts =
    if size > threshold then size
    else
      match stmts with
      | [] ->
          size
      | {s= StmtDecl (_, None); _} :: t ->
          loop size t
      | {s= StmtDecl (_, Some _); _} :: t ->
          loop (size + 1) t
      | {s= StmtReturn _; _} :: t ->
          loop size t
      | {s= StmtBlock inner; _} :: t ->
          let size = loop size inner in
          loop size t
      | {s= StmtIf (_, then_, None); _} :: t ->
          let size = loop (size + 1) [then_] in
          loop size t
      | {s= StmtIf (_, then_, Some else_); _} :: t ->
          let size = loop (size + 1) [then_] in
          let size = loop size [else_] in
          loop size t
      | {s= StmtWhile (_, body); _} :: t ->
          let size = loop (size + 1) [body] in
          loop size t
      | {s= StmtBind _; _} :: t ->
          loop (size + 1) t
      | {s= StmtSwitch (_, cases, _); _} :: t ->
          let n = CCList.fold_left (fun n (_, body) -> n + loop 0 [body]) 0 cases in
          loop (size + 1 + n) t
  in
  let size = loop 0 stmts in
  size <= threshold

(* The shift that is the same as multiplying by the fixed-point constant. The logarithm of zero is
   infinite, which is equal to its floor. *)
let isPowerOfTwo f =
  let n = f *. float_of_int 0x00010000 in
  let l = Float.log2 n in
  if n > 0.0 && l = floor l then Some (int_of_float l - 16) else None

let rec isBuiltinType (t : type_) =
  match t.t with
  | TStruct _ ->
      false
  | TArray (_, t) ->
      isBuiltinType t
  | TTuple l ->
      CCList.for_all isBuiltinType l
  | _ ->
      true

let addPrefix state id = match Util.Maps.Map.find_opt id state.prefixed with None -> id | Some prefixed -> prefixed

(* Names defined by a top statement that receive the output prefix *)
let prefixableNames (t : top_stmt) : string list =
  match t.top with
  | TopType {path; _} | TopAlias {path; _} ->
      [path]
  | TopFunction (def, _) | TopExternal (def, None) ->
      [def.name]
  | TopExternal (_, Some _) ->
      (* externals with a link name are called by that name, unprefixed *)
      []
  | TopConstant (name, _, _, _, _) ->
      [name]

(* Every definition must be prefixed before printing: with -split-files a
   module can be printed before the one defining the names it uses. *)
let makeState (args : Util.Args.args) (stmts : top_stmt list) : state =
  let prefixed =
    match args.output_prefix with
    | None ->
        Util.Maps.Map.empty
    | Some prefix ->
        let names = CCList.flat_map prefixableNames stmts in
        CCList.fold_left (fun map name -> Util.Maps.Map.add name (prefix ^ name) map) Util.Maps.Map.empty names
  in
  {args; prefixed}

let rec print_type_ state (t : type_) =
  match t.t with
  | TEmptyType ->
      Pla.string "void*"
  | TVoid _ ->
      Pla.string "void"
  | TInt ->
      Pla.string "int32_t"
  | TInt16 ->
      Pla.string "int16_t"
  | TReal ->
      Pla.string "float"
  | TBool ->
      Pla.string "bool"
  | TString ->
      Pla.string "std::string"
  | TFix16 ->
      Pla.string "fix16_t"
  | TTuple l ->
      let l = Pla.map_sep Pla.commaspace (print_type_ state) l in
      {%pla|std::tuple<<#l#>>|}
  | TArray (dim, t) ->
      let t = print_type_ state t in
      {%pla|std::array<<#t#>, <#dim#i>>|}
  | TList t ->
      let t = print_type_ state t in
      {%pla|std::vector<<#t#>>|}
  | TStruct {path; _} ->
      let path = addPrefix state path in
      {%pla|<#path#s>|}

let operator (op : Core.Prog.operator) =
  match op with
  | OpAdd ->
      Pla.string "+"
  | OpSub ->
      Pla.string "-"
  | OpMul ->
      Pla.string "*"
  | OpDiv ->
      Pla.string "/"
  | OpMod ->
      Pla.string "%"
  | OpLand ->
      Pla.string "&&"
  | OpLor ->
      Pla.string "||"
  | OpBor ->
      Pla.string "|"
  | OpBand ->
      Pla.string "&"
  | OpBxor ->
      Pla.string "^"
  | OpLsh ->
      Pla.string "<<"
  | OpRsh ->
      Pla.string ">>"
  | OpEq ->
      Pla.string "=="
  | OpNe ->
      Pla.string "!="
  | OpLt ->
      Pla.string "<"
  | OpLe ->
      Pla.string "<="
  | OpGt ->
      Pla.string ">"
  | OpGe ->
      Pla.string ">="

let parenthesize outer inner =
  match (outer, inner) with
  | None, _ ->
      false
  | Some (OpAdd | OpSub), Some (OpDiv | OpMul) ->
      false
  | Some OpAdd, Some OpAdd ->
      false
  | Some OpMul, Some OpMul ->
      false
  | _ ->
      true

let uoperator (op : Core.Prog.uoperator) = match op with UOpNeg -> Pla.string "-" | UOpNot -> Pla.string "not"

(* Two literals cannot be added or compared: they are pointers *)
let rec print_string state (e : exp) =
  let text = print_exp state None e in
  match e.e with EString _ -> {%pla|std::string(<#text#>)|} | _ -> text

and print_exp state (prec : operator option) (e : exp) =
  match e.e with
  | EEmptyValue -> (
    match e.t.t with TList _ -> Pla.string "{}" | _ -> Pla.string "nullptr" )
  | EUnit ->
      Pla.string ""
  | EBool v ->
      Pla.string (if v then "true" else "false")
  (* The literal 2147483648 has 64 bits *)
  | EInt n when n = -2147483648 ->
      Pla.string "(-2147483647 - 1)"
  | EInt n ->
      {%pla|<#n#i>|}
  | EReal n ->
      let n = Util.Vfloat.adapt Single n in
      {%pla|<#n#f>f|}
  | EFixed n ->
      let n = Common.toFixed e.loc n in
      {%pla|<#n#s>|}
  | EString s ->
      Pla.string_quoted s
  | EId id ->
      Pla.string (addPrefix state id)
  | EIndex {e; index} ->
      let e = print_exp state prec e in
      let index = print_exp state prec index in
      {%pla|<#e#>[static_cast<uint32_t>(<#index#>)]|}
  | EArray elems ->
      let rows = Common.splitArray 100 elems in
      let l = Pla.map_sep {%pla|,<#>|} (Pla.map_sep Pla.commaspace (print_exp state prec)) rows in
      (* The outer braces can be omitted only when the elements do not have braces *)
      let isLiteral (e : exp) = match e.e with EArray _ | ERecord _ -> true | _ -> false in
      if CCList.exists isLiteral elems then {%pla|{ { <#l#> } }|} else {%pla|{ <#l#> }|}
  | ECall {path= "fix_mul"; args= [({e= EFixed n1; _} as e1); e2]; _} -> (
    match isPowerOfTwo n1 with
    | None ->
        let args = Pla.map_sep Pla.commaspace (print_exp state prec) [e1; e2] in
        {%pla|fix_mul(<#args#>)|}
    | Some 0 ->
        print_exp state prec e2
    | Some n when n > 0 ->
        let inner = Some OpMul in
        let se2 = print_exp state inner e2 in
        {%pla|(<#se2#> << <#n#i>)|}
    | Some n ->
        let n = -n in
        let inner = Some OpMul in
        let se2 = print_exp state inner e2 in
        {%pla|(<#se2#> >> <#n#i>)|} )
  | ECall {path= "fix_mul"; args= [e1; ({e= EFixed n2; _} as e2)]; _} -> (
    match isPowerOfTwo n2 with
    | None ->
        let args = Pla.map_sep Pla.commaspace (print_exp state prec) [e1; e2] in
        {%pla|fix_mul(<#args#>)|}
    | Some 0 ->
        print_exp state prec e1
    | Some n when n > 0 ->
        let inner = Some OpMul in
        let se1 = print_exp state inner e1 in
        {%pla|(<#se1#> << <#n#i>)|}
    | Some n ->
        let n = -n in
        let inner = Some OpMul in
        let se1 = print_exp state inner e1 in
        {%pla|(<#se1#> >> <#n#i>)|} )
  | ECall {path= "size"; args= [e1]} ->
      let e1 = print_exp state prec e1 in
      {%pla|static_cast<int32_t>(<#e1#>.size())|}
  | ECall {path= "length"; args= [e1]} ->
      let e1 = print_string state e1 in
      {%pla|static_cast<int32_t>(<#e1#>.size())|}
  (* List operations *)
  (* The assignments already copy *)
  | ECall {path= "copy"; args= [e1]} ->
      print_exp state prec e1
  | ECall {path= "list_size"; args= [e1]} ->
      let e1 = print_exp state prec e1 in
      {%pla|static_cast<int32_t>(<#e1#>.size())|}
  | ECall {path= "list_capacity"; args= [e1]} ->
      let e1 = print_exp state prec e1 in
      {%pla|static_cast<int32_t>(<#e1#>.capacity())|}
  | ECall {path= "list_append"; args= [l; v]} ->
      let l = print_exp state prec l in
      let v = print_exp state prec v in
      {%pla|<#l#>.push_back(<#v#>)|}
  | ECall {path= "list_insert"; args= [l; i; v]} ->
      let l = print_exp state prec l in
      let i = print_exp state prec i in
      let v = print_exp state prec v in
      {%pla|<#l#>.insert(<#l#>.begin() + <#i#>, <#v#>)|}
  | ECall {path= "list_remove"; args= [l; i]} ->
      let l = print_exp state prec l in
      let i = print_exp state prec i in
      {%pla|<#l#>.erase(<#l#>.begin() + <#i#>)|}
  | ECall {path= "list_clear"; args= [e1]} ->
      let e1 = print_exp state prec e1 in
      {%pla|<#e1#>.clear()|}
  | ECall {path= "list_reserve"; args= [l; n]} ->
      let l = print_exp state prec l in
      let n = print_exp state prec n in
      {%pla|<#l#>.reserve(<#n#>)|}
  | ECall {path= "list_get"; args= [l; i]} ->
      let l = print_exp state prec l in
      let i = print_exp state prec i in
      {%pla|<#l#>[static_cast<uint32_t>(<#i#>)]|}
  | ECall {path= "list_set"; args= [l; i; v]} ->
      let l = print_exp state prec l in
      let i = print_exp state prec i in
      let v = print_exp state prec v in
      {%pla|(<#l#>[static_cast<uint32_t>(<#i#>)] = <#v#>)|}
  | ECall {path= "not"; args= [e1]} ->
      let e1 = print_exp state prec e1 in
      {%pla|!(<#e1#>)|}
  | ECall {path; args= fargs} ->
      let path = addPrefix state path in
      let args = Pla.map_sep Pla.commaspace (print_exp state prec) fargs in
      {%pla|<#path#s>(<#args#>)|}
  | EUnOp (op, e) ->
      (* A unary operator binds tighter than any binary one. *)
      let operand = print_exp state None e in
      let operand = match e.e with EOp _ -> {%pla|(<#operand#>)|} | _ -> operand in
      let op = uoperator op in
      {%pla|(<#op#> <#operand#>)|}
  | EOp (op, ({e= EString _; _} as e1), e2) ->
      let e1 = print_string state e1 in
      let e2 = print_exp state None e2 in
      let op = operator op in
      {%pla|(<#e1#> <#op#> <#e2#>)|}
  (* The two literals were not joined because the result does not fit *)
  | EOp (op, ({e= EReal _; _} as e1), ({e= EOp (op2, {e= EReal _; _}, _); _} as e2)) when op = op2 ->
      let se1 = print_exp state None e1 in
      let se2 = print_exp state None e2 in
      let op = operator op in
      if parenthesize prec (Some op2) then {%pla|(<#se1#> <#op#> (<#se2#>))|} else {%pla|<#se1#> <#op#> (<#se2#>)|}
  | EOp (op, e1, e2) ->
      let inner = Some op in
      let se1 = print_exp state inner e1 in
      let se2 = print_exp state inner e2 in
      let op = operator op in
      if parenthesize prec inner then {%pla|(<#se1#> <#op#> <#se2#>)|} else {%pla|<#se1#> <#op#> <#se2#>|}
  | EIf {cond; then_; else_} ->
      let cond = print_exp state prec cond in
      let then_ = print_exp state prec then_ in
      let else_ = print_exp state prec else_ in
      {%pla|(<#cond#> ? <#then_#> : <#else_#>)|}
  | ETuple l ->
      let l = Pla.map_sep Pla.commaspace (print_exp state prec) l in
      {%pla|std::make_tuple(<#l#>)|}
  | EMember (e, m) ->
      let e = print_exp state prec e in
      {%pla|<#e#>.<#m#s>|}
  | ETMember (e, m) ->
      let e = print_exp state prec e in
      {%pla|std::get<<#m#i>>(<#e#>)|}
  | ERecord {elems; _} ->
      let printElem (_, v) =
        let v = print_exp state None v in
        {%pla|<#v#>|}
      in
      let elems = Pla.map_sep Pla.commaspace printElem elems in
      {%pla|{ <#elems#> }|}

let rec print_lexp state e =
  match e.l with
  | LWild ->
      Pla.string "_"
  | LId s ->
      Pla.string s
  | LMember (e, m) ->
      let e = print_lexp state e in
      {%pla|<#e#>.<#m#s>|}
  | LIndex {e; index} ->
      let e = print_lexp state e in
      let index = print_exp state None index in
      {%pla|<#e#>[static_cast<uint32_t>(<#index#>)]|}
  | _ ->
      failwith "print_lexp: LTuple not implemented"

let print_dexp (e : dexp) = match e.d with DId (id, _) -> {%pla|<#id#s>|}

let print_member state (n, (t : type_), _, _) =
  let type_str = print_type_ state t in
  (* Add mutable keyword for list members so they can be modified even when context is const *)
  match t.t with
  | TList _ ->
      {%pla|mutable <#type_str#> <#n#s>;|}
  | _ ->
      {%pla|<#type_str#> <#n#s>;|}

let print_arg state ({name; t; const; _} : param) =
  let const = if const then Pla.string "const " else Pla.unit in
  match t.t with
  | TArray (dim, sub) ->
      let sub = print_type_ state sub in
      {%pla|<#const#>std::array<<#sub#>, <#dim#i>>& <#name#s>|}
  | TStruct {path; _} ->
      let path = addPrefix state path in
      {%pla|<#const#><#path#s>& <#name#s>|}
  | TList _ ->
      let t = print_type_ state t in
      {%pla|<#const#><#t#>& <#name#s>|}
  | _ ->
      let t = print_type_ state t in
      {%pla|<#t#> <#name#s>|}

let print_decl state (n, (t : type_)) =
  match t.t with
  | TArray (dim, sub) ->
      let sub = print_type_ state sub in
      let const = if t.const then Pla.string "const " else Pla.unit in
      {%pla|<#const#>std::array<<#sub#>, <#dim#i>> &<#n#s>|}
  | TStruct {path; _} ->
      if t.const then {%pla|const <#path#s> &<#n#s>|} else {%pla|<#path#s> &<#n#s>|}
  | _ ->
      let t = print_type_ state t in
      {%pla|<#t#> <#n#s>|}

let print_decl_alloc state (n, (t : type_)) =
  match t.t with
  | TArray (dim, sub) ->
      let sub = print_type_ state sub in
      {%pla|std::array<<#sub#>, <#dim#i>> <#n#s>|}
  | TStruct {path; _} ->
      if t.const then {%pla|const <#path#s> <#n#s>|} else {%pla|<#path#s> <#n#s>|}
  | _ ->
      let t = print_type_ state t in
      {%pla|<#t#> <#n#s>|}

(* Sets every element of an array. The elements that are arrays are filled in place. *)
let rec print_fill state (name : Pla.t) (def : exp) =
  match def.e with
  | ECall {path= "initializeArray"; args= [def; _]} ->
      let inner = print_fill state (Pla.string "row") def in
      {%pla|for (auto& row : <#name#>) { <#inner#> }|}
  | _ ->
      let def = print_exp state None def in
      {%pla|for (auto& elem : <#name#>) { elem = <#def#>; }|}

(* Whether the value is the result of a call, or a part of it. The elements of a list are in the list. *)
let isPartOfResult (e : exp) : bool =
  let rec root (e : exp) = match e.e with EMember (e, _) | ETMember (e, _) | EIndex {e; _} -> root e | _ -> e in
  match (e.e, (root e).e) with
  | ECall _, _ ->
      true
  | _, ECall {path= "list_get"; _} ->
      false
  | _, ECall _ ->
      true
  | _ ->
      false

let rec print_stmt state s =
  match s.s with
  (* declares and initializes a structure *)
  | StmtDecl (({t= {t= TStruct {path; _}; _}; _} as lhs), None) ->
      let t = print_type_ state lhs.t in
      let init = addPrefix state (path ^ "_init") in
      let lhs = print_dexp lhs in
      {%pla|<#t#> <#lhs#>;<#><#init#s>(<#lhs#>);|}
  | StmtDecl ({d= DId (n, _); t; _}, None) ->
      let t = print_decl_alloc state (n, t) in
      {%pla|<#t#>;|}
  (* A copy cannot be a reference *)
  | StmtDecl ({d= DId (n, _); t; _}, Some {e= ECall {path= "copy"; args= [rhs]}; _}) ->
      let t = print_decl_alloc state (n, t) in
      let rhs = print_exp state None rhs in
      {%pla|<#t#> = <#rhs#>;|}
  (* Special case when initializing an array. Here we declare the variable and not a reference *)
  | StmtDecl ({d= DId (n, _); t; _}, Some ({e= EArray _; _} as rhs)) ->
      let t = print_decl_alloc state (n, t) in
      let rhs = print_exp state None rhs in
      {%pla|<#t#> = <#rhs#>;|}
  (* Special case when initializing an array using initializeArray. Here we declare the variable and not a reference *)
  | StmtDecl ({d= DId (n, _); t; _}, Some {e= ECall {path= "initializeArray"; args= [def; _]}; _}) ->
      let t = print_decl_alloc state (n, t) in
      let fill = print_fill state (Pla.string n) def in
      {%pla|<#t#>; <#fill#>|}
  (* The result of a function call is a value, a reference cannot be bound to it nor to its parts *)
  | StmtDecl ({d= DId (n, _); t= {t= TStruct _ | TArray _; _} as t; _}, Some rhs) when isPartOfResult rhs ->
      let t = print_decl_alloc state (n, t) in
      let rhs = print_exp state None rhs in
      {%pla|<#t#> = <#rhs#>;|}
  (* Special case for structures. When initializing a structure we should not declare a reference *)
  | StmtDecl ({d= DId (n, _); t= {t= TStruct _; _} as t; _}, Some ({e= ERecord _; _} as rhs)) ->
      let t = print_decl_alloc state (n, t) in
      let rhs = print_exp state None rhs in
      {%pla|<#t#> = <#rhs#>;|}
  (* For other case we use refences in the case of structures and arrays *)
  | StmtDecl ({d= DId (n, _); t; _}, Some rhs) ->
      let t = print_decl state (n, t) in
      let rhs = print_exp state None rhs in
      {%pla|<#t#> = <#rhs#>;|}
  | StmtBind ({l= LWild; _}, rhs) ->
      let rhs = print_exp state None rhs in
      {%pla|<#rhs#>;|}
  | StmtBind (lhs, rhs) ->
      let lhs = print_lexp state lhs in
      let rhs = print_exp state None rhs in
      {%pla|<#lhs#> = <#rhs#>;|}
  | StmtReturn e ->
      let e = print_exp state None e in
      {%pla|return <#e#>;|}
  | StmtIf (cond, then_, None) ->
      let cond = print_exp state None cond in
      let then_ = print_block state then_ in
      {%pla|if (<#cond#>) <#then_#>|}
  | StmtIf (cond, then_, Some else_) ->
      let cond = print_exp state None cond in
      let then_ = print_block state then_ in
      let else_ = print_block state else_ in
      {%pla|if (<#cond#>) <#then_#><#>else <#else_#>|}
  | StmtWhile (cond, stmt) ->
      let cond = print_exp state None cond in
      let stmt = print_block state stmt in
      {%pla|while (<#cond#>) <#stmt#>|}
  | StmtBlock stmts ->
      let stmt = Pla.map_sep_all Pla.newline (print_stmt state) stmts in
      {%pla|{<#stmt#+>}|}
  | StmtSwitch (e, cases, default_case) ->
      let e = print_exp state None e in
      let break = Pla.string "break;" in
      let cases =
        Pla.map_sep_all Pla.newline
          (fun (e1, body) ->
            let e1 = print_exp state None e1 in
            let body = print_case state body in
            {%pla|case <#e1#>:<#body#+><#break#+>|} )
          cases
      in
      let default_case =
        Option.map
          (fun body ->
            let body = print_case state body in
            Pla.indent {%pla|default:<#body#+><#break#+>|} )
          default_case
      in
      let default_case = Option.value default_case ~default:Pla.unit in
      {%pla| switch (<#e#>) {<#cases#+><#default_case#><#>}|}

(* A jump to a case cannot skip the declarations of the previous ones, so they need their own scope *)
and print_case state (body : stmt) =
  let isDecl (s : stmt) = match s.s with StmtDecl _ -> true | _ -> false in
  let stmts = match body.s with StmtBlock stmts -> stmts | _ -> [body] in
  if CCList.exists isDecl stmts then Pla.indent (print_block state body) else print_stmt state body

and print_block state body =
  match body with
  | {s= StmtBlock stmts; _} ->
      let stmts = Pla.map_sep_all Pla.newline (print_stmt state) stmts in
      {%pla|{<#stmts#+>}|}
  | _ ->
      let stmt = print_stmt state body in
      {%pla|{<#stmt#+><#>}|}

let print_function_def state (def : function_def) =
  let name = Pla.string (addPrefix state def.name) in
  let args = Pla.map_sep Pla.commaspace (print_arg state) def.args in
  let ret = print_type_ state (snd def.t) in
  {%pla|<#ret#> <#name#>(<#args#>)|}

let print_top_stmt state ~allow_inline (target : target) t =
  match (t.top, target) with
  | TopFunction (def, body), Header ->
      let inline = allow_inline && isSmall [body] in
      let def = print_function_def state def in
      if inline then
        let body = print_block state body in
        {%pla|static_inline <#def#> <#body#><#><#>|}
      else {%pla|<#def#>;<#><#>|}
  | TopFunction (def, body), Implementation ->
      let inline = allow_inline && isSmall [body] in
      if inline then Pla.unit
      else
        let def = print_function_def state def in
        let body = print_block state body in
        {%pla|<#def#> <#body#><#><#>|}
  | TopFunction _, _ ->
      Pla.unit
  | TopExternal (def, None), Header ->
      let def = print_function_def state def in
      {%pla|extern <#def#>;<#>|}
  | TopExternal (def, Some link_name), Header ->
      let args = Pla.map_sep Pla.commaspace (print_arg state) def.args in
      let ret = print_type_ state (snd def.t) in
      {%pla|extern <#ret#> <#link_name#s>(<#args#>);<#>|}
  | TopExternal _, _ ->
      Pla.unit
  | TopType {path; members}, Header ->
      let path = addPrefix state path in
      let members = Pla.map_sep {%pla|<#>|} (print_member state) members in
      {%pla|typedef struct <#path#s> {<#members#+><#>} <#path#s>;<#><#>|}
  | TopAlias {path; alias_of}, Header ->
      let path = addPrefix state path in
      let alias_of = addPrefix state alias_of in
      {%pla|typedef struct <#alias_of#s> <#path#s>;<#><#>|}
  | TopType _, _ ->
      Pla.unit
  | TopAlias _, _ ->
      Pla.unit
  | TopConstant (name, _, t, rhs, _), Tables when isBuiltinType t ->
      let prefixed_name = addPrefix state name in
      let t = print_type_ state t in
      let rhs = print_exp state None rhs in
      {%pla|static const <#t#> <#prefixed_name#s> = <#rhs#+>;<#><#>|}
  | TopConstant (name, _, t, rhs, _), Header when not (isBuiltinType t) ->
      let prefixed_name = addPrefix state name in
      let t = print_type_ state t in
      let rhs = print_exp state None rhs in
      {%pla|static const <#t#> <#prefixed_name#s> = <#rhs#+>;<#><#>|}
  | TopConstant _, _ ->
      Pla.unit

let print_prog args ~allow_inline target t = Pla.map_join (print_top_stmt args ~allow_inline target) t

let makeIfdef file =
  let def = CCString.replace ~sub:"." ~by:"_" (String.uppercase_ascii (Filename.basename file)) in
  ({%pla|
#ifndef <#def#s>
#define <#def#s>
|}, {%pla|
#endif // <#def#s>
|})

let getLibName output = match output with None -> "MyLib" | Some name -> Filename.basename name

let getTemplateCode (name : string option) (args : Util.Args.args) (stmts : top_stmt list) =
  match name with
  | Some "pd" ->
      T_pd.generate (getLibName args.output) stmts
  | Some "performance" ->
      T_performance.generateC args
  | Some "mathematica" ->
      T_mathematica.generate (getLibName args.output) stmts
  | None ->
      ((Pla.unit, Pla.unit), (Pla.unit, Pla.unit))
  | Some name ->
      Util.Error.raiseErrorMsg ("Unknown template '" ^ name ^ "'")

let getLegend (args : Util.Args.args) =
  match (args.header, args.header_file) with
  | None, None ->
      Common.legend
  | Some text, _ ->
      Pla.string text
  | _, Some file -> (
    match Util.FileIO.read file with
    | None ->
        Common.legend
    | Some text ->
        Pla.wrap (Pla.string "/*") (Pla.string "*/") (Pla.string text) )

(* Emits the vultin files matching the compiler version. Skipped when printing
   to stdout.

   Every runtime file is emitted, unchanged: they have fixed names and are
   shared by every program generated into the same directory (or reachable
   through the include path), so they cannot be specialized for one of them.
   A program pays only for what it uses because the features built on the C++
   standard library are in separate headers that its generated headers
   include only when needed ([Usage.runtimeIncludes]). *)
let vultinFiles (args : Util.Args.args) =
  match args.output with
  | None ->
      []
  | Some file ->
      let dir = Filename.dirname file in
      let legend = Common.legend in
      CCList.map
        (fun (name, contents) ->
          let body = Pla.string contents in
          ({%pla|<#legend#><#><#body#>|}, Filename.concat dir name) )
        Vultin_embedded.files

let generateSplit (args : Util.Args.args) template (stmts : top_stmt list) =
  let legend = getLegend args in
  let state = makeState args stmts in
  let dir = CCOption.map_or ~default:"" (fun file -> Filename.dirname file) args.output in
  let main_header_file = Common.setExt ".h" args.output in
  let impl_file = Common.setExt ".cpp" args.output in
  (* with an output prefix the module files are prefixed too, so programs
     sharing modules can be generated into the same directory *)
  let moduleFileName mname = CCOption.map_or ~default:mname (fun prefix -> prefix ^ mname) args.output_prefix in
  let makeIncludes files =
    Pla.map_sep_all Pla.newline
      (fun inc ->
        let inc = moduleFileName inc in
        {%pla|#include "<#inc#s>.h"|} )
      files
  in
  let generateClassic deps_table (mname, stmts) =
    let output = Some (Filename.concat dir (moduleFileName mname)) in
    let allow_inline = false in
    let header = print_prog state ~allow_inline Header stmts in
    let impl = print_prog state ~allow_inline Implementation stmts in
    let tables = print_prog state ~allow_inline Tables stmts in
    let header_file = Common.setExt ".h" output in
    let header_file_base = Filename.basename header_file in
    let impl_file = Common.setExt ".cpp" output in
    let deps : Usage.file_deps =
      match CCList.assoc_opt ~eq:String.equal mname deps_table with
      | Some deps ->
          deps
      | None ->
          {interface= []; body= []}
    in
    let header_includes = makeIncludes deps.interface in
    let impl_includes = makeIncludes deps.body in
    let header =
      let ifdef, endif = makeIfdef header_file in
      let features = Usage.detect stmts in
      let runtime_includes = Usage.runtimeIncludes features in
      let requires = Usage.runtimeRequirements header_file_base features in
      {%pla|<#legend#><#ifdef#><#><#runtime_includes#><#><#header_includes#><#><#requires#><#><#header#><#endif#>|}
    in
    let impl =
      {%pla|<#legend#><#><#>#include "<#header_file_base#s>"<#><#impl_includes#><#><#tables#><#><#><#impl#>|}
    in
    [(header, header_file); (impl, impl_file)]
  in
  let (timpl_start, timpl_end), (theader_start, theader_end) = getTemplateCode template args stmts in
  let vultin = vultinFiles args in
  let stmts = Common.splitByFile stmts in
  let () =
    (* the aggregated header and implementation use the output name: a module
       with the same name would silently overwrite them *)
    let output_base = Filename.basename (CCOption.get_or ~default:"output" args.output) in
    match CCList.find_opt (fun (mname, _) -> moduleFileName mname = output_base) stmts with
    | Some (mname, _) ->
        Util.Error.raiseErrorMsg
          ( "The output name '" ^ output_base ^ "' conflicts with the file '" ^ mname
          ^ ".vult' when using -split-files. Use a different output name (-o)." )
    | None ->
        ()
  in
  let deps_table = Usage.fileDependencies stmts in
  let files = CCList.flat_map (generateClassic deps_table) stmts in
  let include_list = makeIncludes (CCList.map fst stmts) in
  (Pla.join [timpl_start; timpl_end], impl_file)
  :: (Pla.join [theader_start; include_list; theader_end], main_header_file)
  :: (vultin @ files)

let generateSingle (args : Util.Args.args) template (stmts : top_stmt list) =
  let legend = getLegend args in
  let state = makeState args stmts in
  let allow_inline = true in
  let header = print_prog state ~allow_inline Header stmts in
  let impl = print_prog state ~allow_inline Implementation stmts in
  let tables = print_prog state ~allow_inline Tables stmts in
  let (timpl_start, timpl_end), (theader_start, theader_end) = getTemplateCode template args stmts in
  let impl = Pla.join [timpl_start; impl; timpl_end] in
  let header = Pla.join [theader_start; header; theader_end] in
  let header_file = Common.setExt ".h" args.output in
  let tables_file = Common.setExt ".tables.h" args.output in
  let impl_file = Common.setExt ".cpp" args.output in
  let header_file_base = Filename.basename header_file in
  let tables_file_base = Filename.basename tables_file in
  let header =
    let ifdef, endif = makeIfdef header_file in
    let features = Usage.detect stmts in
    let runtime_includes = Usage.runtimeIncludes features in
    let requires = Usage.runtimeRequirements header_file_base features in
    {%pla|<#legend#><#ifdef#><#><#runtime_includes#><#>#include "<#tables_file_base#s>"<#><#requires#><#><#header#><#endif#>|}
  in
  let impl = {%pla|<#legend#><#><#>#include "<#header_file_base#s>"<#><#><#impl#>|} in
  let tables =
    let ifdef, endif = makeIfdef tables_file in
    {%pla|<#legend#><#ifdef#><#tables#><#endif#>|}
  in
  [(header, header_file); (impl, impl_file); (tables, tables_file)] @ vultinFiles args

let generate split output template (stmts : top_stmt list) =
  if split then generateSplit output template stmts else generateSingle output template stmts
