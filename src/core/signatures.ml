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

(* Prints the declarations of a program without the bodies of the functions (-sig), with the types
   found by the type checker:

     fun Osc.phasor(freq : real) : real  // has memory
     and Osc.reset() : unit  // has memory

   The generic functions have no types until they are used, so they are printed as they were
   written. *)

open Util
open Typed
module Tags = Pparser.Ptags
module Print = Pparser.Syntax.Print

type keyword = Fun | And | External

let keywordName (keyword : keyword) : string = match keyword with Fun -> "fun" | And -> "and" | External -> "external"

(* The name used in the code to refer to a declaration of a module *)
let qualified (module_name : string) (name : string) : string = module_name ^ "." ^ name

let pathName ({id; n; _} : path) : string = match n with Some module_name -> qualified module_name id | None -> id

(* The type as it is written in the code. The types that were not determined are printed as '_'. *)
let rec typeName (t : type_) : string =
  match t.tx with
  | TENoReturn _ ->
      "unit"
  | TEUnbound _ ->
      "_"
  | TEId path ->
      pathName path
  | TESize n ->
      string_of_int n
  | TEOption (_, alternatives) ->
      String.concat " | " (CCList.map typeName alternatives)
  | TEComposed (name, elems) ->
      Printf.sprintf "%s(%s)" name (typeNames elems)
  | TEFunction (args, ret) ->
      Printf.sprintf "(%s) -> %s" (typeNames args) (typeName ret)

and typeNames (types : type_ list) : string = String.concat ", " (CCList.map typeName types)

let tagsText (tags : Tags.tags) : string = match tags with [] -> "" | _ -> " " ^ Pla.print (Tags.print_tags tags)

let functionLine (keyword : keyword) ~(name : string) ~(args : string list) ~(ret : string) (tags : Tags.tags) : string
    =
  Printf.sprintf "%s %s(%s)%s%s" (keywordName keyword) name (String.concat ", " args) ret (tagsText tags)

let declaration (keyword : keyword) (subst : Subst.t) (module_name : string) (def : function_def) : string =
  let isContext (arg : arg) = String.equal arg.name Env.context_name in
  let context, args = CCList.partition isContext def.args in
  let args = CCList.map (fun (arg : arg) -> arg.name ^ " : " ^ typeName (Subst.zonk subst arg.t)) args in
  let ret = " : " ^ typeName (Subst.zonk subst (snd def.t)) in
  let memory = match context with [] -> "" | _ :: _ -> "  // has memory" in
  functionLine keyword ~name:(qualified module_name def.name.id) ~args ~ret def.tags ^ memory

let rec companions (def : function_def) : function_def list =
  match def.next with Some (next, _) -> next :: companions next | None -> []

let functions (subst : Subst.t) (module_name : string) (def : function_def) : string list =
  declaration Fun subst module_name def :: CCList.map (declaration And subst module_name) (companions def)

(* The external functions of the wave files have generated companions. Only the one that returns the
   number of samples is meant to be used. *)
let externals (subst : Subst.t) (module_name : string) (def : function_def) : string list =
  let isPublic (companion : function_def) : bool = CCString.suffix ~suf:"_samples" companion.name.id in
  let generated : function_def list =
    CCList.filter isPublic (companions def) |> CCList.map (fun (def : function_def) -> {def with tags= []})
  in
  CCList.map (declaration External subst module_name) (def :: generated)

(* {1 Generic functions} *)

let writtenType (t : Pparser.Syntax.type_ option) : string =
  match t with Some t -> " : " ^ Pla.print (Print.type_ t) | None -> ""

let genericParameter (param : Pparser.Syntax.param_slot) : string =
  match param with
  | SlotArg (name, t, _) ->
      name ^ writtenType t
  | SlotGeneric (GParamFunction (name, t)) ->
      "'" ^ name ^ writtenType t
  | SlotGeneric (GParamType name) ->
      "'" ^ name
  | SlotGeneric (GParamConstant (name, t, _)) ->
      "'" ^ name ^ writtenType (Some t)

let rec genericFunctions (keyword : keyword) (module_name : string) (def : Pparser.Syntax.function_def) : string list =
  let args = CCList.map genericParameter def.params in
  let next = match def.next with Some next -> genericFunctions And module_name next | None -> [] in
  (functionLine keyword ~name:(qualified module_name def.name) ~args ~ret:(writtenType def.t) def.tags ^ "  // generic")
  :: next

(* The functions of a parsed file by their names *)
let parsedFunctions (file : Pparser.Parse.parsed_file) : Pparser.Syntax.function_def Maps.Map.t =
  CCList.fold_left
    (fun found (s : Pparser.Syntax.top_stmt) ->
      match s.top with STopFunction def -> Maps.Map.add def.name def found | _ -> found )
    Maps.Map.empty file.stmts

(* {1 Programs} *)

let topStatement (subst : Subst.t) (module_name : string) (parsed : Pparser.Syntax.function_def Maps.Map.t)
    (s : top_stmt) : string list =
  match s.top with
  | TopFunction (def, _) ->
      functions subst module_name def
  | TopExternal (def, _) ->
      externals subst module_name def
  | TopGenericPlaceholder name ->
      Option.fold ~none:[] ~some:(genericFunctions Fun module_name) (Maps.Map.find_opt name parsed)
  | TopType {path; members} ->
      let member (name, t, _, _) = Printf.sprintf "val %s : %s;" name (typeName (Subst.zonk subst t)) in
      [Printf.sprintf "type %s { %s }" (qualified module_name path.id) (String.concat " " (CCList.map member members))]
  | TopAlias {path; alias_of} ->
      [Printf.sprintf "type %s : %s" (qualified module_name path.id) (pathName alias_of)]
  | TopEnum {path; members} ->
      [Printf.sprintf "enum %s { %s }" (qualified module_name path.id) (String.concat ", " (CCList.map fst members))]
  | TopConstant (path, _, t, _, _) ->
      [Printf.sprintf "constant %s : %s" (qualified module_name path.id) (typeName (Subst.zonk subst t))]

(** The declarations of the modules defined in the given files *)
let print (files : string list) (subst : Subst.t) (parsed : Pparser.Parse.parsed_file list)
    (modules : (string * top_stmt list) list) : string =
  let requested =
    CCList.filter (fun (file : Pparser.Parse.parsed_file) -> CCList.mem ~eq:String.equal file.file files) parsed
  in
  let moduleLines (file : Pparser.Parse.parsed_file) =
    let stmts = Option.value ~default:[] (CCList.assoc_opt ~eq:String.equal file.name modules) in
    CCList.concat_map (topStatement subst file.name (parsedFunctions file)) stmts
  in
  String.concat "\n" (CCList.concat_map moduleLines requested)
