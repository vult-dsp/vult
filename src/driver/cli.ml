(*
   The MIT License (MIT)

   Copyright (c) 2021 Leonardo Laguna Ruiz, Carl Jönsson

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
open Util.Args
open Pparser
open Core
open Generators

let hasFailed (result : test_result) : bool = Option.is_some result.failure

let showTestResult (result : test_result) : unit =
  match result.failure with
  | None ->
      print_endline ("PASS " ^ result.test)
  | Some reason ->
      Printf.printf "FAIL %s (%s:%i): %s\n" result.test (Loc.file result.loc) (Loc.line result.loc) reason

let showTestResults (results : test_result list) : unit =
  CCList.iter showTestResult results ;
  let failed = CCList.count hasFailed results in
  match results with
  | [] ->
      prerr_endline "No tests were found. The tests are functions tagged with @[test]."
  | _ :: _ ->
      Printf.printf "%i passed, %i failed\n" (CCList.length results - failed) failed

let writeFiles (args : args) (files : (Pla.t * string) list) : unit =
  CCList.iter
    (fun (text, filename) ->
      let code = Pla.print text in
      if Filename.check_suffix filename ".table" then FileIO.write_bytes filename code |> ignore
      else if args.force_write then FileIO.write filename code |> ignore
      else FileIO.writeIfDifferent filename code |> ignore )
    files

let showResult (args : args) (output : output) : unit =
  match output with
  | Version v
  | Message v
  | EvalResult v
  | AudioRendered v
  | ParsedCode v
  | Typed v
  | Prog v
  | Interpret v
  | Signatures v ->
      print_endline v
  | Dependencies deps ->
      String.concat " " deps |> print_endline
  | GeneratedCode files when args.output <> None ->
      writeFiles args files
  | GeneratedCode files ->
      CCList.iter (fun (text, _) -> print_endline (Pla.print text)) files
  | TestResults results ->
      showTestResults results
  | CheckOk ->
      ()
  | Errors errors ->
      prerr_endline (Error.reportErrors errors)
  | Warnings warnings ->
      prerr_endline (Error.reportWarnings warnings)

let showJson (args : args) ~(success : bool) (results : output list) : unit =
  let write = function GeneratedCode files when args.output <> None -> writeFiles args files | _ -> () in
  CCList.iter write results ;
  JsonReport.report args ~success results |> Yojson.Safe.pretty_to_string |> print_endline

(* Running no tests is a failure, since it is likely a mistake *)
let isSuccess (output : output) : bool =
  match output with
  | Errors _ | TestResults [] ->
      false
  | TestResults results ->
      not (CCList.exists hasFailed results)
  | Version _
  | Message _
  | Dependencies _
  | ParsedCode _
  | EvalResult _
  | Typed _
  | GeneratedCode _
  | Prog _
  | Interpret _
  | Signatures _
  | CheckOk
  | AudioRendered _
  | Warnings _ ->
      true

(* With the flag -verify, reports the bugs of the stage of the compiler that produced the program *)
let verify (args : args) (stage : string) (prog : Prog.top_stmt list) : unit = if args.verify then Verify.run stage prog

(* The warnings about the accuracy of the tables and about their inputs *)
let findTableWarnings iprog (stmts : Prog.top_stmt list) : Error.warning list =
  Error.sortWarnings (Table_accuracy.check iprog stmts @ Table_inputs.check iprog stmts)

let asWarnings (warnings : Error.warning list) : output list =
  match warnings with [] -> [] | _ :: _ -> [Warnings warnings]

let checkTables (args : args) iprog (stmts : Prog.top_stmt list) : output list =
  if args.tables && (args.check || args.code <> NoCode) then
    asWarnings (Util.Profile.time "Check tables" (fun () -> findTableWarnings iprog stmts))
  else []

let generateCode args (stmts, iprog, acc) =
  let stmts = Constants.evaluate iprog stmts in
  (* The tables that are created next use the runtime of the target, so this is the last check *)
  verify args "constants" stmts ;
  let original = stmts in
  (* Before the tables are generated, so their lookups are built in the target's precision. *)
  let has_fixed =
    match args.code with
    | CppCode ->
        true
    (* The report of the ranges is about C++ when there is no target *)
    | NoCode ->
        args.dranges
    | JSCode | LuaCode | JavaCode | JuliaCode | PythonCode | ZigCode ->
        false
  in
  let stmts = if has_fixed then stmts else Passes.fix16ToReal stmts in
  (* The tables depend on the types of the target. Without one, the warnings are about C++. *)
  let checked = match args.code with NoCode -> original | _ -> stmts in
  (* The tables were checked after type checking; -check skips their (slow) evaluation *)
  let stmts =
    if args.tables && not args.check then Util.Profile.time "Generate Tables" (fun () -> Tables.create args iprog stmts)
    else stmts
  in
  (* After the tables are created, because it runs their functions, which can use random numbers *)
  let acc = checkTables args iprog checked @ acc in
  let acc = if args.dranges then acc @ [Message (Value_ranges.report stmts)] else acc in
  let acc = if args.dtables then acc @ [Prog (Pla.print (Prog.Print.print_prog stmts))] else acc in
  (* -check runs every stage that can report an error, but does not generate code *)
  if args.check then acc @ [CheckOk]
  else if args.code <> NoCode || args.dcode then
    let stmts = Util.Profile.time "Convert" (fun () -> Tocode.prog args stmts) in
    let stmts = if args.shorten then Shorten.run stmts else stmts in
    let prog_out = if args.dcode then [Prog (Pla.print (Prog.Print.print_prog stmts))] else [] in
    let code =
      match args.code with
      | NoCode ->
          []
      | CppCode ->
          Util.Profile.time "Generate Code" (fun () -> Cpp.generate args.split args args.template stmts)
      | LuaCode ->
          Lua.generate args stmts
      | JSCode ->
          Js.generate args stmts
      | JavaCode ->
          Java.generate args stmts
      | JuliaCode ->
          Julia.generate args stmts
      | PythonCode ->
          Python.generate args stmts
      | ZigCode ->
          Zig.generate args stmts
    in
    (* The generators return a Pla.t that only runs when it is printed, and printing happens after
       the error handler in [driver] is out of scope. Rendering the files here keeps the errors the
       templates raise (an out-of-range fixed-point literal, an unsupported cast) reportable. *)
    let code = CCList.map (fun (text, file) -> (Pla.string (Pla.print text), file)) code in
    (GeneratedCode code :: prog_out) @ acc
  else acc

(* Reports the runtime errors of an evaluation (constants, -eval, -render) as errors *)
let reportRuntimeErrors (f : unit -> 'a) : 'a =
  try f () with
  | Interpreter.Runtime_error {msg; loc= Some loc; calls} when Interpreter.isKnownLoc loc ->
      Error.raiseError ~code:IndexOutOfRange ~notes:(Interpreter.callNotes calls) ("Runtime error: " ^ msg) loc
  | Interpreter.Runtime_error failure ->
      Error.raiseErrorMsg ("Runtime error: " ^ Interpreter.describeFailure failure)
  | Division_by_zero ->
      Error.raiseErrorMsg "Runtime error: Integer division by zero"

(* Compiles the program for the interpreter *)
let compileForInterpreter ?(limit : Interpreter.limit option) ?(mode : Interpreter.mode option) (args : args)
    (prog : Prog.top_stmt list) : Interpreter.iprog =
  (* Only the evaluations that show a result compare it with the one of the generated tables *)
  let make_monitor =
    if args.tables && (Option.is_some args.eval || args.run_tests) then Some Table_inputs.monitor else None
  in
  Interpreter.transformProgram ?limit ?mode ?make_monitor (Tables.expandWaves args prog)

(* Evaluates the expression of -eval. When there is a problem, it is evaluated again in a slower way that finds the place
   and the calls. *)
let evaluate (args : args) env (prog : Prog.top_stmt list) (iprog : Interpreter.iprog) (expression : string) :
    output list =
  let random = Random.get_state () in
  let evaluateIn iprog = Interpreter.evaluateMainExpression args env iprog expression in
  let evaluateTraced () =
    let traced = compileForInterpreter ~mode:Traced args prog in
    Random.set_state random ;
    let result = evaluateIn traced in
    let origin = Interpreter.takeNanOrigin traced in
    let nan = if Interpreter.containsNan result then Option.bind origin Interpreter.nanWarning else None in
    (result, Option.to_list nan @ Interpreter.takeFindings traced)
  in
  let result, warnings =
    match evaluateIn iprog with
    | exception Interpreter.Runtime_error _ ->
        evaluateTraced ()
    | result -> (
      match Interpreter.takeFindings iprog with
      | [] when not (Interpreter.containsNan result) ->
          (result, [])
      (* The traced program has more nested calls, so it can reach their limit *)
      | findings -> (
        try evaluateTraced () with Interpreter.Runtime_error _ -> (result, findings) ) )
  in
  asWarnings warnings @ [EvalResult (Interpreter.printDvalue result)]

let compileCode (args : args) env stmts : Prog.top_stmt list * Interpreter.iprog * output list =
  let env, stmts = Toprog.convert args env stmts in
  verify args "toprog" stmts ;
  let prog = Util.Profile.time "Passes" (fun () -> Passes.run ~observe:(verify args) args stmts) in
  let iprog = Util.Profile.time "Compile" (fun () -> reportRuntimeErrors (fun () -> compileForInterpreter args prog)) in
  let prog_out = if args.dprog then [Prog (Pla.print (Prog.Print.print_prog prog))] else [] in
  let eval_out =
    match args.eval with
    | Some fn ->
        Util.Profile.time "Eval" (fun () -> reportRuntimeErrors (fun () -> evaluate args env prog iprog fn))
    | None ->
        []
  in
  let render_out =
    match args.render with
    | Some tag ->
        let filename, duration =
          Util.Profile.time "Render" (fun () ->
              reportRuntimeErrors (fun () -> Interpreter.renderAudioExpression args env iprog tag) )
        in
        [AudioRendered (Printf.sprintf "Audio rendered to: %s (%.3fs)" filename duration)]
    | None ->
        []
  in
  (prog, iprog, eval_out @ render_out @ prog_out)

(* The iterations and calls to find the values of the constants, which may never end while the program is edited *)
let max_constant_steps = 1_000_000

(* The warnings that need the whole program, for the tools that do not generate code *)
let analyzeTables (args : args) env stmts : Error.warning list =
  let _, stmts = Toprog.convert args env stmts in
  let prog = Passes.run args stmts in
  let iprog = compileForInterpreter ~limit:(Remaining max_constant_steps) args prog in
  findTableWarnings iprog (Constants.evaluate iprog prog)

(* The names of the files given by the user, without the modules they use *)
let inputNames (args : args) : string list = CCList.map (function File name | Code (name, _) -> name) args.files

(* Runs the tests declared in the files given by the user *)
let runTests (args : args) env stmts : output list =
  let tests = UnitTest.find (inputNames args) stmts in
  let prog, fast, _ = compileCode args env stmts in
  let traced = lazy (compileForInterpreter ~mode:Traced args prog) in
  let results = CCList.map (TestRunner.run args {fast; traced}) tests in
  let warnings = if Lazy.is_val traced then Interpreter.takeFindings (Lazy.force traced) else [] in
  asWarnings warnings @ [TestResults results]

let version = Version.version

let warningsOutput (env : Env.env) : output list =
  match Env.getWarnings env with [] -> [] | warnings -> [Warnings warnings]

let driver (args : args) : output list =
  try
    if args.show_version then [Version version]
    else if args.show_guide then [Message Guide.text]
    else
      (* Parse the files *)
      match args.files with
      | [] ->
          [Message ("vult " ^ version ^ " - https://github.com/vult-dsp/vult\nno input files")]
      | _ ->
          let parsed, _file_deps = Util.Profile.time "Load files" (fun () -> Loader.loadFiles args args.files) in
          if args.deps then CCList.map (fun r -> r.Parse.file) parsed |> fun s -> [Dependencies s]
          else if args.dparse then
            CCList.map (fun (r : Parse.parsed_file) -> ParsedCode (Syntax.Print.print r.stmts)) parsed
          else if args.dump_sexpr then
            CCList.map
              (fun (r : Parse.parsed_file) ->
                ParsedCode (String.concat "\n" (CCList.map Syntax.SExpr.print_top_stmt r.stmts)) )
              parsed
          else if args.signatures then
            let env, modules = Typechecking.typecheck args parsed in
            warningsOutput env @ [Signatures (Signatures.print (inputNames args) env.subst parsed modules)]
          else
            (* The tests are not part of the generated code *)
            let withoutTests (file : Parse.parsed_file) = {file with stmts= UnitTest.remove file.stmts} in
            let parsed = if args.run_tests || args.code = NoCode then parsed else CCList.map withoutTests parsed in
            let env, stmts =
              Util.Profile.time "Typechecking" (fun () -> Typechecking.typecheck_and_elaborate args parsed)
            in
            let warnings = warningsOutput env in
            if args.dtyped then warnings @ [Typed (Pla.print (Typed.print_prog ~locs:args.dlocs stmts))]
            else if args.dtoprog then
              let _, prog = Toprog.convert args env stmts in
              warnings @ [Prog (Pla.print (Prog.Print.print_prog prog))]
            else if args.run_tests then warnings @ runTests args env stmts
            else warnings @ (compileCode args env stmts |> generateCode args)
  with Error.Errors errors when args.debug = false -> [Errors errors]

let run (args : args) : unit =
  let results = driver args in
  let success = CCList.for_all isSuccess results in
  let () =
    match args.format with Text -> CCList.iter (showResult args) results | Json -> showJson args ~success results
  in
  if args.profile then Util.Profile.show () ;
  exit (if success then 0 else 1)

let main () =
  let args = processArguments () in
  run args
