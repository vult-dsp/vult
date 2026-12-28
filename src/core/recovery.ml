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

(* The state needed to continue the type checking after an error, in order to report all of them.

   An error can leave names without a known type: the variable declared by the wrong statement or the
   function that contains it. Checking the code that uses those names would report errors that are only
   a consequence of the first one, so the names are recorded here as unknown and that code is skipped.
   A skipped statement can make other names unknown in the same way. *)

open Util
module Set = Maps.Set

type t =
  { errors: Error.t list (* The last one found is the first *)
  ; variables: Set.t (* The unknown variables of the current function and its companions *)
  ; declarations: Set.t (* The unknown functions, types and constants, as 'Module.name' *)
  ; incomplete: bool (* Whether something was wrong or skipped in the code being checked *) }

let start : t = {errors= []; variables= Set.empty; declarations= Set.empty; incomplete= false}

let addErrors (r : t) (errors : Error.t list) : t = {r with errors= CCList.rev_append errors r.errors; incomplete= true}

(* Searching a similar name compares the unknown one with all the others, so it is only done for the
   first errors of a program. *)
let max_errors_with_suggestions = 100

let canSuggest (r : t) : bool = CCList.compare_length_with r.errors max_errors_with_suggestions < 0

let qualified (module_name : string) (name : string) : string = module_name ^ "." ^ name

let addVariables (r : t) (names : string list) : t = {r with variables= Set.add_list r.variables names}

let addDeclarations (r : t) (module_name : string) (names : string list) : t =
  {r with declarations= Set.add_list r.declarations (CCList.map (qualified module_name) names)}

let isUnknown (r : t) (module_name : string) (path : Pparser.Syntax.path) : bool =
  match path.n with
  | Some n ->
      Set.mem (qualified n path.id) r.declarations
  | None ->
      Set.mem path.id r.variables || Set.mem (qualified module_name path.id) r.declarations

(** The errors found since [before], the last one first *)
let errorsSince (before : t) (r : t) : Error.t list =
  CCList.take (CCList.length r.errors - CCList.length before.errors) r.errors

(** Replaces the last error that was found *)
let replaceLast (r : t) (error : Error.t) : t =
  match r.errors with [] -> r | _ :: previous -> {r with errors= error :: previous}

(** The errors in the order they were found. The statements that are expanded, like 'match', can report
    the same error several times. *)
let errors (r : t) : Error.t list =
  let key (error : Error.t) =
    match error with
    | PointedError (loc, problem) ->
        Printf.sprintf "%s:%i:%i: %s" (Loc.to_string loc) loc.start_pos.pos_cnum loc.end_pos.pos_cnum problem.msg
    | SimpleError msg ->
        msg
  in
  let add (seen, errors) error =
    let key = key error in
    if Set.mem key seen then (seen, errors) else (Set.add key seen, error :: errors)
  in
  let _, errors = CCList.fold_left add (Set.empty, []) (CCList.rev r.errors) in
  CCList.rev errors
