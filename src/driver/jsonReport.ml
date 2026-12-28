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

(* The results of the compiler as a JSON object (-format json), for the tools that call it:

     { "success": false,
       "diagnostics":
         [ { "severity": "error", "code": "type-mismatch", "message": "...", "hint": "...",
             "file": "osc.vult", "range": {"start": {"line": 3, "column": 10}, "end": {...}},
             "fix": {"range": {...}, "replacement": "1.0"},
             "notes": [ {"message": "...", "file": "osc.vult", "range": {...}} ] } ],
       "tests": [ {"name": "Osc.level", "passed": true, "file": "osc.vult", "line": 8} ],
       "outputs": [ {"type": "eval", "value": "0.5"} ] }

   The lines start at 1 and the columns at 0, and the end of a range is not included in it, the same
   as in the text messages. The columns count bytes. The fields without a value are omitted. *)

open Util
open Util.Args

let position (line : int) (column : int) : Yojson.Safe.t = `Assoc [("line", `Int line); ("column", `Int column)]

let range (loc : Loc.t) : Yojson.Safe.t =
  let end_pos = loc.end_pos in
  `Assoc
    [ ("start", position (Loc.startLine loc) (Loc.startColumn loc))
    ; ("end", position (Loc.endLine loc) (end_pos.pos_cnum - end_pos.pos_bol)) ]

let diagnostic (severity : string) (loc : Loc.t option) ({msg; code; advice; notes} : Error.problem) : Yojson.Safe.t =
  let hint = match advice with Some {hint; _} -> [("hint", `String hint)] | None -> [] in
  let place = match loc with Some loc -> [("file", `String (Loc.file loc)); ("range", range loc)] | None -> [] in
  let fix =
    match advice with
    | Some {fix= Some {fix_loc; replacement}; _} ->
        [("fix", `Assoc [("range", range fix_loc); ("replacement", `String replacement)])]
    | Some {fix= None; _} | None ->
        []
  in
  let note ({note_loc; note} : Error.note) =
    `Assoc [("message", `String note); ("file", `String (Loc.file note_loc)); ("range", range note_loc)]
  in
  let notes = match notes with [] -> [] | _ :: _ -> [("notes", `List (CCList.map note notes))] in
  `Assoc
    ( [("severity", `String severity); ("code", `String (Error.codeName code)); ("message", `String (String.trim msg))]
    @ hint @ place @ fix @ notes )

let error (error : Error.t) : Yojson.Safe.t =
  match error with
  | PointedError (loc, problem) ->
      diagnostic "error" (Some loc) problem
  | SimpleError msg ->
      diagnostic "error" None {msg; code= Other; advice= None; notes= []}

let warning ({loc; problem} : Error.warning) : Yojson.Safe.t = diagnostic "warning" (Some loc) problem

let test (result : test_result) : Yojson.Safe.t =
  let failure = match result.failure with Some reason -> [("message", `String reason)] | None -> [] in
  `Assoc
    ( [ ("name", `String result.test)
      ; ("passed", `Bool (Option.is_none result.failure))
      ; ("file", `String (Loc.file result.loc))
      ; ("line", `Int (Loc.line result.loc)) ]
    @ failure )

(* The results that are not diagnostics or tests *)
let output (args : args) (result : output) : Yojson.Safe.t list =
  let text kind value = [`Assoc [("type", `String kind); ("value", `String value)]] in
  match result with
  | Version v ->
      text "version" v
  | Message v ->
      text "message" v
  | Dependencies files ->
      [`Assoc [("type", `String "dependencies"); ("value", `List (CCList.map (fun file -> `String file) files))]]
  | ParsedCode v ->
      text "parsed" v
  | EvalResult v ->
      text "eval" v
  | Typed v ->
      text "typed" v
  | Prog v ->
      text "prog" v
  | Interpret v ->
      text "interpret" v
  | Signatures v ->
      text "signatures" v
  | AudioRendered v ->
      text "audio" v
  | GeneratedCode files ->
      (* The code is only included when it is not written to files *)
      let content code = if Option.is_some args.output then [] else [("code", `String (Pla.print code))] in
      let file (code, name) = `Assoc (("file", `String name) :: content code) in
      [`Assoc [("type", `String "code"); ("value", `List (CCList.map file files))]]
  | CheckOk | TestResults _ | Errors _ | Warnings _ ->
      []

let report (args : args) ~(success : bool) (results : output list) : Yojson.Safe.t =
  let diagnostics = function
    | Errors errors ->
        CCList.map error errors
    | Warnings warnings ->
        CCList.map warning warnings
    | _ ->
        []
  in
  let tests = function TestResults results -> CCList.map test results | _ -> [] in
  `Assoc
    [ ("success", `Bool success)
    ; ("diagnostics", `List (CCList.concat_map diagnostics results))
    ; ("tests", `List (CCList.concat_map tests results))
    ; ("outputs", `List (CCList.concat_map (output args) results)) ]
