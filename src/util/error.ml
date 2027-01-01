(*
   The MIT License (MIT)

   Copyright (c) 2014-2024 Leonardo Laguna Ruiz, Carl Jönsson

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

(** Represents the different types of errors *)

(** The kind of a problem. It lets the tools handle a problem without reading its message. *)
type code =
  | Syntax
  | TypeMismatch
  | UnknownName
  | UnknownType
  | DeclaredLater
  | InvalidTest
  | Unused
  | UnknownAttribute
  | MemoryReset
  | IndexOutOfRange
  | TableInput
  | TableAccuracy
  | NotANumber
  | MissingReturn
  | DivisionByZero
  | ShiftCount
  | IncompleteMatch
  | RepeatedCase
  | Unreachable
  | EndlessLoop
  | EndlessRecursion
  | IntegerDivision
  | NoEffect
  | MemoryUse
  | Other

(** The replacement of a piece of code that corrects a problem *)
type fix = {fix_loc: Loc.t; replacement: string}

(** A sentence that tells how to correct a problem and, when it is known, the exact change *)
type advice = {hint: string; fix: fix option}

(** Another place in the code that helps to understand a problem *)
type note = {note_loc: Loc.t; note: string}

type problem = {msg: string; code: code; advice: advice option; notes: note list}

type t = PointedError of Loc.t * problem | SimpleError of string

exception Errors of t list

(** A problem in the code that does not stop the compilation *)
type warning = {loc: Loc.t; problem: problem}

let codeName (code : code) : string =
  match code with
  | Syntax ->
      "syntax"
  | TypeMismatch ->
      "type-mismatch"
  | UnknownName ->
      "unknown-name"
  | UnknownType ->
      "unknown-type"
  | DeclaredLater ->
      "declared-later"
  | InvalidTest ->
      "invalid-test"
  | Unused ->
      "unused"
  | UnknownAttribute ->
      "unknown-attribute"
  | MemoryReset ->
      "memory-reset"
  | IndexOutOfRange ->
      "index-out-of-range"
  | TableInput ->
      "table-input"
  | TableAccuracy ->
      "table-accuracy"
  | NotANumber ->
      "not-a-number"
  | MissingReturn ->
      "missing-return"
  | DivisionByZero ->
      "division-by-zero"
  | ShiftCount ->
      "shift-count"
  | IncompleteMatch ->
      "incomplete-match"
  | RepeatedCase ->
      "repeated-case"
  | Unreachable ->
      "unreachable"
  | EndlessLoop ->
      "endless-loop"
  | EndlessRecursion ->
      "endless-recursion"
  | IntegerDivision ->
      "integer-division"
  | NoEffect ->
      "no-effect"
  | MemoryUse ->
      "memory-use"
  | Other ->
      "other"

let advice ?(fix : fix option) (hint : string) : advice = {hint; fix}

let replaceWith (fix_loc : Loc.t) (replacement : string) : fix = {fix_loc; replacement}

(** The message of a problem followed by its advice *)
let fullMessage (problem : problem) : string =
  match problem.advice with
  | None ->
      problem.msg
  | Some {hint; _} ->
      let msg = String.trim problem.msg in
      msg ^ (if String.ends_with ~suffix:"." msg then " " else ". ") ^ hint

(** Takes a location and returns a string in the format "<label>: file:line:c1-c2: " *)
let locationMessage (label : string) (location : Loc.t) : string =
  let col_start = Loc.startColumn location in
  let col_end = Loc.endColumn location in
  Printf.sprintf "%s: %s:%i:%i-%i: " label (Loc.file location) (Loc.line location) col_start col_end

let errorLocationMessage (location : Loc.t) : string = locationMessage "Error" location

(** Takes the current line and a location returns a string pointing to the
    location *)
let errorLocationIndicator (line : string) (location : Loc.t) : string =
  let col_start = max (Loc.startColumn location) 0 in
  let col_end =
    if Loc.startLine location <> Loc.endLine location then String.length line else max (Loc.endColumn location) 0
  in
  let pointer = if col_end - col_start <> 0 then String.make (col_end - col_start) '^' else " ^ " in
  Printf.sprintf "%s\n%s%s\n" line (String.make col_start ' ') pointer

(** Gives the lines of the source of a location *)
type reader = Loc.source -> string array

(** Creates a reader that loads and splits each source once. Use the same one to report several
    errors. *)
let sourceReader () : reader =
  let loaded : (Loc.source, string array) Hashtbl.t = Hashtbl.create 4 in
  let load (source : Loc.source) =
    match source with
    | File filename ->
        Option.fold ~none:[||] ~some:(fun contents -> Array.of_list (CCString.lines contents)) (FileIO.read filename)
    | Text code ->
        Array.of_list (CCString.lines code)
  in
  fun source ->
    match Hashtbl.find_opt loaded source with
    | Some lines ->
        lines
    | None ->
        let lines = load source in
        Hashtbl.add loaded source lines ; lines

(** Returns the lines corresponding to the given location *)
let getErrorLines (reader : reader) (location : Loc.t) : string =
  let lines = reader location.source in
  (* The location can point past the text: the lexer counts the empty line after a final newline,
     and a file read from disk can be shorter than the text that was parsed *)
  let line n = if n >= 0 && n < Array.length lines then lines.(n) else "" in
  let result =
    match (Loc.line location, lines) with
    | _, [||] ->
        ""
    | (0 | 1), _ ->
        line 0
    | n, _ ->
        line (n - 2) ^ "\n" ^ line (n - 1)
  in
  CCString.replace ~sub:"\t" ~by:" " result

(** The notes of a problem, each with the line of code it refers to *)
let reportNotes ~(show_file : bool) (reader : reader) (problem : problem) : string =
  let report {note_loc; note} =
    let header =
      if show_file then locationMessage "Note" note_loc else Printf.sprintf "Note: line %i: " (Loc.line note_loc)
    in
    let lines = getErrorLines reader note_loc in
    let line = match String.rindex_opt lines '\n' with Some i -> CCString.drop (i + 1) lines | None -> lines in
    header ^ note ^ "\n" ^ errorLocationIndicator line note_loc
  in
  String.concat "" (CCList.map report problem.notes)

(** Takes an error and the lines of the code and returns an error message *)
let reportErrorString (reader : reader) (error : t) : string =
  match error with
  | SimpleError msg ->
      msg ^ "\n"
  | PointedError (location, problem) ->
      let msg = fullMessage problem in
      let loc = errorLocationMessage location in
      let line = getErrorLines reader location in
      let indicator = errorLocationIndicator line location in
      loc ^ msg ^ "\n" ^ indicator ^ reportNotes ~show_file:true reader problem

let reportErrors (errors : t list) : string =
  CCList.map (reportErrorString (sourceReader ())) errors |> String.concat "\n"

let reportWarningString (reader : reader) (warning : warning) : string =
  let loc = locationMessage "Warning" warning.loc in
  let line = getErrorLines reader warning.loc in
  let indicator = errorLocationIndicator line warning.loc in
  loc ^ fullMessage warning.problem ^ "\n" ^ indicator ^ reportNotes ~show_file:true reader warning.problem

let reportWarnings (warnings : warning list) : string =
  CCList.map (reportWarningString (sourceReader ())) warnings |> String.concat "\n"

(** Returns a tuple with the error an all its information *)
let reportErrorStringNoLoc (reader : reader) (error : t) : string * string * int * int =
  match error with
  | PointedError (location, problem) ->
      let msg = fullMessage problem in
      let col_start = Loc.startColumn location in
      let line = getErrorLines reader location in
      let indicator = errorLocationIndicator line location in
      let full_msg = msg ^ "\n" ^ indicator ^ reportNotes ~show_file:false reader problem in
      (full_msg, Loc.file location, Loc.line location, col_start)
  | SimpleError msg ->
      (msg, "-", 0, 0)

(** Returns a tuple with the warning an all its information *)
let reportWarningStringNoLoc (reader : reader) (warning : warning) : string * string * int * int =
  reportErrorStringNoLoc reader (PointedError (warning.loc, warning.problem))

(** Joins two errors *)
let joinErrors : t list -> t list -> t list = CCList.append

(** Joins two optional errors *)
let joinErrorOptions : t list option -> t list option -> t list option =
 fun maybeErr1 maybeErr2 ->
  match (maybeErr1, maybeErr2) with
  | (Some _ as ret), None ->
      ret
  | None, (Some _ as ret) ->
      ret
  | Some err1, Some err2 ->
      Some (joinErrors err1 err2)
  | None, None ->
      None

(** Joins a list of optional errors *)
let joinErrorOptionsList : t list option list -> t list option = CCList.fold_left joinErrorOptions None

let makeError ?(code = Other) ?(advice : advice option) ?(notes = []) (msg : string) (loc : Loc.t) : t =
  PointedError (loc, {msg; code; advice; notes})

let syntaxError ?(advice : advice option) ((loc, msg) : Loc.t * string) : t = makeError ~code:Syntax ?advice msg loc

let makeWarning ?(advice : advice option) ?(notes = []) (code : code) (msg : string) (loc : Loc.t) : warning =
  {loc; problem= {msg; code; advice; notes}}

(** The warnings in the order of the code *)
let sortWarnings (warnings : warning list) : warning list =
  let position (w : warning) = (Loc.file w.loc, w.loc.start_pos.pos_cnum) in
  let compare a b = CCPair.compare String.compare Int.compare (position a) (position b) in
  CCList.stable_sort compare warnings

let fixedOutOfRange (value : float) : string =
  Printf.sprintf "Value '%f' is out of range for fixed-point numbers. Must be between -32768 and 32767" value

let raiseError ?(code : code option) ?(advice : advice option) ?(notes : note list option) (msg : string) (loc : Loc.t)
    =
  raise (Errors [makeError ?code ?advice ?notes msg loc])

let raiseErrorMsg (msg : string) = raise (Errors [SimpleError msg])
