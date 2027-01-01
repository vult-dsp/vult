(*
   The MIT License (MIT)

   Copyright (c) 2021 Leonardo Laguna Ruiz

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
open OUnit2

(*open Core.Prog*)

open Util
open Tcommon
module Diff = Util.Diff

let () = Util.Vfloat.reduce_precision := true

let test_directory = Filename.concat initial_dir "test"

let in_test_directory path = Filename.concat test_directory path

let in_tmp_dir path = Filename.concat tmp_dir path

(* The tests run in parallel runners that share tmp_dir, and generating C++ also emits the
   runtime files (vultin.hpp / vultin.cpp) next to the generated code. Every test that
   generates and compiles code works inside its own directory to avoid races between runners. *)
let makeTestDir (name : string) : string =
  let dir = in_tmp_dir name in
  let () = if Sys.command ("mkdir -p " ^ dir) <> 0 then failwith ("failed to create " ^ dir) in
  dir

(* Runs a command inside a directory without changing the working directory of the test
   runner: the tests run several per process, and an assert_failure raised between a
   Sys.chdir and its restore would leave every later test in the wrong directory. *)
let runInDir (dir : string) (cmd : string) : int = Sys.command (Printf.sprintf "cd %s && %s" (Filename.quote dir) cmd)

(** checks if node can be called with flag -c *)
let has_node =
  if tryToRun ("node -c " ^ in_test_directory "other/test.js") then
    let () = print_endline "Js syntax will be checked" in
    true
  else
    let () = print_endline "Js syntax will not be checked" in
    false

(** checks if luajit can be called *)
let has_lua =
  if tryToRun ("luajit -bl " ^ in_test_directory "other/test.lua" ^ " > out") then
    let () = print_endline "Lua syntax will be checked" in
    true
  else
    let () = print_endline "Lua syntax will not be checked" in
    false

(** checks if julia can be called *)
let has_julia =
  if tryToRun "julia --check-bounds=no --compile=min --optimize=0 -e 'exit(0)' > out 2>&1" then
    let () = print_endline "Julia syntax will be checked" in
    true
  else
    let () = print_endline "Julia syntax will not be checked" in
    false

(** checks if python3 can be called *)
let has_python =
  if tryToRun ("python3 -m py_compile " ^ in_test_directory "other/test.py") then
    let () = print_endline "Python syntax will be checked" in
    true
  else
    let () = print_endline "Python syntax will not be checked" in
    false

(** checks if a C++ compiler is available to build and run the table regression checks *)
let has_cpp =
  if tryToRun "c++ --version > out 2>&1" then
    let () = print_endline "Generated tables will be checked" in
    true
  else
    let () = print_endline "Generated tables will not be checked" in
    false

let has_wl = false
(*
   if tryToRun "wolframscript --version > out" then (
   let () = print_endline "Wolfram Language syntax will be checked" in
   true)
   else (
   let () = print_endline "Wolfram Language not be checked" in
   false)
*)

let parser_files =
  [ "stmt_val_mem.vult"
  ; "stmt_functions.vult"
  ; "stmt_types.vult"
  ; "stmt_external.vult"
  ; "stmt_misc.vult"
  ; "exp_basic.vult"
  ; "exp_misc.vult"
  ; "exp_precedence.vult"
  ; "exp_array.vult"
  ; "exp_tuples.vult"
  ; "array_syntax.vult"
  ; "mem_tag.vult"
  ; "member_access.vult"
  ; "stmt_call.vult"
  ; "new_type_spec.vult"
  ; "unbound.vult" ]

let warnings_files =
  [ "unused.vult"
  ; "same_position.vult"
  ; "lint.vult"
  ; "ranges.vult"
  ; "mistakes.vult"
  ; "deep.vult"
  ; "table_inputs.vult"
  ; "table_accuracy.vult" ]

let errors_files =
  [ "error1.vult"
  ; "error2.vult"
  ; "error3.vult"
  ; "error4.vult"
  ; "error5.vult"
  ; "error6.vult"
  ; "error7.vult"
  ; "error9.vult"
  ; "error10.vult"
  ; "error13.vult"
  ; "error14.vult"
  ; "error15.vult"
  ; "error16.vult"
  ; "error17.vult"
  ; "error18.vult"
  ; "error19.vult"
  ; "error20.vult"
  ; "error21.vult"
  ; "error22.vult"
  ; "error23.vult"
  ; "error24.vult"
  ; "error25.vult"
  ; "error26.vult"
  ; "error27.vult"
  ; "error28.vult"
  ; "error29.vult"
  ; "error30.vult"
  ; "error31.vult"
  ; "error32.vult"
  ; "error33.vult"
  ; "error34.vult"
  ; "error35.vult"
  ; "error36.vult"
  ; "error37.vult"
  ; "error38.vult"
  ; "error39.vult"
  ; "error40.vult"
  ; "error41.vult"
  ; "error42.vult"
  ; "error43.vult"
  ; "error44.vult"
  ; "error45.vult"
  ; "error46.vult"
  ; "error47.vult"
  ; "error48.vult"
  ; "error49.vult"
  ; "error50.vult"
  ; "error51.vult"
  ; "error52.vult"
  ; "error53.vult"
  ; "error54.vult"
  ; "error55.vult"
  ; "error56.vult"
  ; "error57.vult"
  ; "error58.vult"
  ; "error59.vult"
  ; "error60.vult"
  ; "error61.vult"
  ; "error62.vult"
  ; "error63.vult"
  ; "error64.vult"
  ; "error65.vult"
  ; "error66.vult"
  ; "error67.vult"
  ; "error68.vult"
  ; "error69.vult"
  ; "error70.vult"
  ; "error71.vult"
  ; "error72.vult"
  ; "error73.vult"
  ; "error74.vult"
  ; "error75.vult"
  ; "error76.vult"
  ; "error77.vult"
  ; "error78.vult"
  ; "error79.vult"
  ; "error80.vult"
  ; "error81.vult"
  ; "error82.vult"
  ; "error83.vult"
  ; "error84.vult"
  ; "error85.vult"
  ; "error86.vult"
  ; "error87.vult"
  ; "error88.vult"
  ; "error89.vult"
  ; "error90.vult"
  ; "error91.vult"
  ; "error92.vult"
  ; "error93.vult"
  ; "error94.vult"
  ; "error95.vult"
  ; "error96.vult"
  ; "error97.vult"
  ; "error98.vult"
  ; "error99.vult"
  ; "error100.vult"
  ; "error101.vult"
  ; "error102.vult"
  ; "error103.vult"
  ; "error104.vult"
  ; "error105.vult"
  ; "error106.vult"
  ; "error107.vult"
  ; "error108.vult"
  ; "error109.vult"
  ; "error110.vult"
  ; "error111.vult"
  ; "error112.vult"
  ; "error113.vult"
  ; "error114.vult"
  ; "error115.vult"
  ; "error116.vult"
  ; "error117.vult"
  ; "error118.vult"
  ; "error119.vult"
  ; "error120.vult"
  ; "error121.vult"
  ; "error122.vult"
  ; "error123.vult"
  ; "error124.vult"
  ; "error125.vult"
  ; "error126.vult"
  ; "error127.vult"
  ; "error128.vult"
  ; "error129.vult"
  ; "error130.vult"
  ; "error131.vult"
  ; "error132.vult"
  ; "error133.vult"
  ; "error134.vult"
  ; "error135.vult"
  ; "error136.vult"
  ; "error137.vult"
  ; "error138.vult"
  ; "error139.vult" ]

let template_files =
  [ "sf_f.vult"
  ; "sff_f.vult"
  ; "sff_ff.vult"
  ; "sfi_fi.vult"
  ; "af_f.vult"
  ; "aff_f.vult"
  ; "aff_ff.vult"
  ; "afi_fi.vult"
  ; "pd_osc0.vult"
  ; "pd_ctrl.vult"
  ; "pd_msg.vult" ]

let vcv_template_files = ["vcv_template.vult"; "vcv_vco.vult"; "vcv_config.vult"]

let perf_files =
  [ "saw_eptr_perf.vult"
  ; "saw_ptr1_perf.vult"
  ; "saw_ptr2_perf.vult"
  ; "saw_r_perf.vult"
  ; "sawcore_perf.vult"
  ; "saw_blit_perf.vult"
  ; "blit_perf.vult"
  ; "noise_perf.vult"
  ; "phd_perf.vult"
  ; "sine_perf.vult"
  ; "tricore_perf.vult"
  ; "svf_perf.vult"
  ; "ladder_euler_perf.vult"
  ; "rescomb_perf.vult"
  ; "bitcrush_perf.vult"
  ; "saturate_soft_perf.vult"
  ; "saturate_perf.vult"
  ; "clipper_perf.vult"
  ; "short_delay_perf.vult" ]

(* Each file is evaluated and main() must return exactly the expected value *)
let interpreter =
  [ ("annotated_constants.vult", 100)
  ; ("arithmetic.vult", 1000)
  ; ("arrays_structs.vult", 5000)
  ; ("builtins.vult", 3000)
  ; ("constant.vult", 8000)
  ; ("control_flow.vult", 2000)
  ; ("edge_cases.vult", 7000)
  ; ("function_calls_in_constants.vult", 1)
  ; ("functions.vult", 4000)
  ; ("identifier_names.vult", 500)
  ; ("math_builtins.vult", 900)
  ; ("generics.vult", 1)
  ; ("generics_comprehensive.vult", 800)
  ; ("generics_statements.vult", 200)
  ; ("generics_context_chains.vult", 600)
  ; ("generics_cross_module.vult", 600)
  ; ("companion_cross_module.vult", 1000)
  ; ("companion_return_infer.vult", 700)
  ; ("spec_name_collision.vult", 1100)
  ; ("spec_name_user_function.vult", 3011)
  ; ("generics_companion_instances.vult", 1123)
  ; ("generics_tuple_return.vult", 42)
  ; ("recursive_late_state.vult", 14)
  ; ("generics_lhs_intrinsic.vult", 10)
  ; ("generics_lhs_index_call.vult", 600)
  ; ("generics_multiple_types.vult", 600)
  ; ("generics_nested.vult", 600)
  ; ("generics_nested_state.vult", 1000)
  ; ("generics_recursive.vult", 600)
  ; ("generics_shared_types.vult", 3600)
  ; ("generics_stress.vult", 2100)
  ; ("generics_type_positions.vult", 1000)
  ; ("specialization_const_params.vult", 21000)
  ; ("specialization_const_precision.vult", 600)
  ; ("specialization_interleaved.vult", 12000)
  ; ("specialization_lhs_index.vult", 2100)
  ; ("specialization_companions.vult", 2100)
  ; ("specialization_companions_typed.vult", 600)
  ; ("specialization_nonspec_types.vult", 600)
  ; ("instance_state.vult", 7000)
  ; ("int16_test.vult", 1000)
  ; ("memory_state.vult", 6000)
  ; ("nested_arrays.vult", 400)
  ; ("nested_if_expressions.vult", 300)
  ; ("vm_lvalues.vult", 600)
  ; ("vm_strings.vult", 700)
  ; ("vm_tail_jump.vult", 800)
  ; ("nonnegative_floor.vult", 1)
  ; ("parallel_assign.vult", 1267)
  ; ("qualified_enum_patterns.vult", 100)
  ; ("range_optimization.vult", -1)
  ; ("strength_reduction.vult", 523)
  ; ("type_intrinsics.vult", 1000)
  ; ("tuple_variables.vult", 4549)
  ; ("long_chains.vult", 42)
  ; ("companion_type_alias.vult", 3)
  ; ("record_inference.vult", 5005)
  ; ("record_literals.vult", 15037)
  ; ("enum_inference.vult", 21111)
  ; ("unit_function.vult", 2)
  ; ("generic_tuple_declaration.vult", 704)
  ; ("effect_order.vult", -18898)
  ; ("irandom_range.vult", 1)
  ; ("list_records.vult", 3600)
  ; ("discarded_calls.vult", 110)
  ; ("generics_composed_types.vult", 600) ]

let passes_files =
  [ "cancel_terms.vult"
  ; "split_mem.vult"
  ; "tuple_assign.vult"
  ; "if_to_stmt.vult"
  ; "context_simple.vult"
  ; "context_nested.vult"
  ; "tuple_to_types.vult"
  ; "simplify.vult"
  ; "constant_folding.vult"
  ; "algebraic_identities.vult"
  ; "strength_reduction.vult"
  ; "local_optimization.vult"
  ; "external_calls.vult"
  ; "output_references.vult"
  ; "nested_if.vult"
  ; "companion_instances.vult" ]

let all_files =
  [ "web/phasedist.vult"
  ; "web/synth1.vult"
  ; "web/synth2.vult"
  ; "web/template.vult"
  ; "web/volume.vult"
  ; "web/delay.vult"
  ; "../test/passes/wav_file.vult"
  ; "effects/bitcrush.vult"
  ; "effects/short_delay.vult"
  ; "effects/saturate_soft.vult"
  ; "effects/saturate.vult"
  ; "effects/rescomb.vult"
  ; "env/ad.vult"
  ; "env/adsr.vult"
  ; "env/ahr.vult"
  ; "env/lfo.vult"
  ; "env/swept.vult"
  ; "filters/ladder.vult"
  ; "filters/svf.vult"
  ; "midi/gates.vult"
  ; "midi/monocv.vult"
  ; "midi/polycv.vult"
  ; "osc/blit.vult"
  ; "osc/noise.vult"
  ; "osc/phd.vult"
  ; "osc/saw_eptr.vult"
  ; "osc/saw_ptr1.vult"
  ; "osc/saw_ptr2.vult"
  ; "osc/saw_r.vult"
  ; "osc/phase.vult"
  ; "osc/sawcore.vult"
  ; "osc/sine.vult"
  ; "osc/tricore.vult"
  ; "units/kick.vult"
  ; "units/voice_4.vult"
  ; "features/DataTypes.vult"
  ; "features/GenericArrays.vult"
  ; "features/InstanceArray.vult"
  ; "features/IterLoop.vult"
  ; "features/StringType.vult"
  ; "features/FixedAndFloat.vult"
  ; "features/Tables.vult"
  ; "features/Waves.vult"
  ; "features/SaveState.vult"
  ; "features/Match.vult"
  ; "features/Constants.vult"
  ; "features/ConstSpecialization.vult"
  ; "features/EmptyTypes.vult"
  ; "../test/compile/defined_types.vult"
  ; "../test/compile/array_defined_type.vult"
  ; "../test/compile/array_return.vult"
  ; "../test/compile/array_instance.vult"
  ; "../test/compile/array_dimension.vult"
  ; "../test/compile/array_sizes.vult"
  ; "../test/compile/division_by_zero.vult"
  ; "../test/compile/switch_default.vult"
  ; "../test/compile/multi_return.vult"
  ; "../test/compile/multi_iter.vult"
  ; "../test/compile/array_no_const.vult"
  ; "../test/compile/constness.vult"
  ; "../test/compile/constant_interpreter.vult"
  ; "../test/compile/record_init.vult"
  ; "../test/compile/bool_casts.vult"
  ; "../test/compile/list_test.vult"
  ; "../test/interpreter/companion_return_infer.vult"
  ; "../test/interpreter/spec_name_collision.vult"
  ; "../test/interpreter/tuple_variables.vult"
  ; "../test/interpreter/companion_type_alias.vult"
  ; "../test/interpreter/record_inference.vult"
  ; "../test/interpreter/record_literals.vult"
  ; "../test/interpreter/enum_inference.vult" ]

(* Writes the outputs of the compiler. The warnings are tested separately, so they are not printed. *)
let showResult (args : Args.args) (result : Args.output) : unit =
  match result with Args.Warnings _ -> () | result -> Driver.Cli.showResult args result

let includes =
  ["effects"; "env"; "filters"; "midi"; "osc"; "unit"; "util"]
  |> CCList.map (fun dir -> in_test_directory ("../examples/" ^ dir))

(* multi-module examples used to check the -split-files mode *)
let split_files = ["units/kick.vult"; "units/voice_4.vult"; "effects/rescomb.vult"]

let test_random_code =
  let rec loop n = if n > 0 then Printf.sprintf "test%i.vult" n :: loop (n - 1) else [] in
  loop 1

(** Flags that defines if a baseline should be created for tests *)
let update_test = Conf.make_bool "update" false "Creates a file with the current results"
(** Flags that defines if we should use the command line version of the compiler *)

(** Flags that defines if we should use the command line version of the compiler *)
let internal_test = Conf.make_bool "internal" false "Uses static linked compiler instead of the command line"

let write file contents =
  let oc = open_out file in
  Printf.fprintf oc "%s" contents ; close_out oc

let read file =
  let ic = open_in file in
  let n = in_channel_length ic in
  let s = Bytes.create n in
  really_input ic s 0 n ; close_in ic ; Bytes.to_string s

let readOutputAndReference (create : bool) (outdir : string) (output, reference) =
  let output_txt =
    if Sys.file_exists output then
      let contents = read output in
      let () = Sys.remove output in
      contents
    else assert_failure (Printf.sprintf "The file '%s' was not generated" output)
  in
  let reference = Filename.concat outdir (Filename.basename reference) in
  let reference_txt =
    if create then
      let () = write reference output_txt in
      output_txt
    else if Sys.file_exists reference then read reference
    else assert_failure (Printf.sprintf "The file '%s' has no reference data" reference)
  in
  (output_txt, reference_txt)

(** Returns the contents of the reference file for the given vult file *)
let readReference (update : bool) (ext : string) (contents : string) (file : string) (outdir : string) : string =
  let basefile = Filename.chop_extension (Filename.basename file) in
  let ref_file = Filename.concat outdir (basefile ^ "." ^ ext) in
  if update then
    let () = write ref_file contents in
    contents
  else if Sys.file_exists ref_file then read ref_file
  else assert_failure (Printf.sprintf "The file '%s' has no reference data" file)

(** Asserts if the file does not exists *)
let checkFile (filename : string) : string =
  if Sys.file_exists filename then filename else assert_failure (Printf.sprintf "The file '%s' does not exits" filename)

let showResults (result : Pparser.Parse.parsed_file) : string = Pparser.Syntax.Print.print result.stmts

(** Module to perform parsing tests *)
module ParserTest = struct
  let process (fullfile : string) : string = Pparser.Parse.parseFile fullfile |> fun a -> showResults a

  let run (file : string) context =
    let folder = "parser" in
    let fullfile = checkFile (in_test_directory (folder ^ "/" ^ file)) in
    let current = process fullfile in
    let reference = readReference (update_test context) "base" current fullfile (in_test_directory folder) in
    assert_equal ~cmp:Diff.compare ~msg:("Parsing file " ^ fullfile)
      ~pp_diff:(fun ff (a, b) -> Format.fprintf ff "\n%s" (Diff.lineDiff file a b))
      reference current

  let get files = "parser" >::: CCList.map (fun file -> Filename.basename file >:: run file) files
end

module ErrorTest = struct
  let process (fullfile : string) =
    let basefile = in_tmp_dir @@ Filename.chop_extension (Filename.basename fullfile) in
    (* The whole pipeline, without generating code, so that the errors of the table evaluation
       are reported too *)
    let args = Args.{test_arguments with includes} in
    let args = {args with output= Some basefile; files= [File fullfile]} in
    let results = Driver.Cli.driver args in
    CCList.fold_left
      (fun s a ->
        match a with
        | Args.Errors e ->
            CCList.map
              (fun a ->
                let msg, _, _, _ = Error.reportErrorStringNoLoc (Error.sourceReader ()) a in
                msg )
              e
            @ s
        | _ ->
            s )
      [] results
    |> String.concat "\n"

  let run (file : string) context =
    let folder = "errors" in
    let fullfile = checkFile (in_test_directory (folder ^ "/" ^ file)) in
    let current = process fullfile in
    let reference = readReference (update_test context) "base" current fullfile (in_test_directory folder) in
    assert_equal ~cmp:Diff.compare ~msg:("Error mismatch in file " ^ fullfile)
      ~pp_diff:(fun ff (a, b) -> Format.fprintf ff "\n%s" (Diff.lineDiff file a b))
      reference current

  let get files = "errors" >::: CCList.map (fun file -> Filename.basename file >:: run file) files
end

module WarningTest = struct
  let process (fullfile : string) =
    let args = Args.{test_arguments with includes; check= true; files= [File fullfile]} in
    let warnings =
      Driver.Cli.driver args
      |> CCList.concat_map (function
        | Args.Warnings warnings ->
            warnings
        | Args.Errors errors ->
            assert_failure (Error.reportErrors errors)
        | _ ->
            [] )
    in
    let show warning =
      let msg, _, line, col = Error.reportWarningStringNoLoc (Error.sourceReader ()) warning in
      Printf.sprintf "%i:%i: %s" line col msg
    in
    CCList.map show warnings |> String.concat "\n"

  let run (file : string) context =
    let folder = "warnings" in
    let fullfile = checkFile (in_test_directory (folder ^ "/" ^ file)) in
    let current = process fullfile in
    let reference = readReference (update_test context) "base" current fullfile (in_test_directory folder) in
    assert_equal ~cmp:Diff.compare
      ~msg:("Warning mismatch in file " ^ fullfile)
      ~pp_diff:(fun ff (a, b) -> Format.fprintf ff "\n%s" (Diff.lineDiff file a b))
      reference current

  let get files = "warnings" >::: CCList.map (fun file -> Filename.basename file >:: run file) files
end

(** Module to perform transformation tests *)
module PassesTest = struct
  let show o = match o with Args.Prog s -> s | _ -> ""

  let process (fullfile : string) : string =
    let args = Args.{test_arguments with dprog= true; files= [File fullfile]} in
    Driver.Cli.driver args |> CCList.map show |> String.concat "\n"

  let run (file : string) context =
    let folder = "passes" in
    let fullfile = checkFile (in_test_directory (folder ^ "/" ^ file)) in
    let current = process fullfile in
    let reference = readReference (update_test context) "base" current fullfile (in_test_directory folder) in
    assert_equal ~cmp:Diff.compare ~msg:("Transforming file " ^ fullfile)
      ~pp_diff:(fun fmt (a, b) -> Format.fprintf fmt "\n%s" (Diff.lineDiff file a b))
      reference current

  let get files = "passes" >::: CCList.map (fun file -> Filename.basename file >:: run file) files
end

(** Tries to compile all the examples *)
module RandomCompileTest = struct
  let compileFile (dir : string) (file : string) =
    let basename = Filename.chop_extension (Filename.basename file) in
    let cmd =
      Printf.sprintf
        "gcc -O0 -Wno-return-type -Wno-div-by-zero -Wno-narrowing -Wno-constant-logical-operand -Wno-division-by-zero \
         -Wno-unused-value -Wno-tautological-compare -Wconversion -I%s -c %s -o %s"
        (in_test_directory "../runtime") file basename
    in
    if runInDir dir cmd <> 0 then assert_failure ("Failed to compile " ^ file)

  let generateCPP (filename : string) (output : string) : unit =
    let args = Args.{test_arguments with files= [File filename]; code= CppCode; output= Some output} in
    let seed = Hashtbl.hash filename in
    let code = RandProg.run (seed + 1) in
    write filename code ;
    let parser_results = Pparser.Parse.parseString (Some filename) code in
    let env, stmts = Core.Typechecking.typecheck_and_elaborate args [parser_results] in
    let stmts, iprog, _ = Driver.Cli.compileCode args env stmts in
    let gen = Driver.Cli.generateCode args (stmts, iprog, []) in
    writeFiles args gen

  let run (file : string) _ =
    let output = Filename.chop_extension (Filename.basename file) in
    let dir = makeTestDir ("random_" ^ output) in
    let in_dir name = Filename.concat dir name in
    generateCPP (in_dir file) (in_dir output) ;
    assert_bool "No code generated" (Sys.file_exists (in_dir (output ^ ".cpp"))) ;
    compileFile dir (output ^ ".cpp")

  let get files = "compile" >::: CCList.map (fun file -> Filename.basename file ^ ".float" >:: run file) files
end

(** Functional checks of the generated lookup tables: the fixture is compiled with the C++
    backend and the resulting tables are evaluated at their edges by tables_regression_main.cpp,
    which compares them against the functions they were fitted on. This exercises behavior the
    code snapshots cannot: the upper endpoint of tables with bound_check = false, the clamping
    of fixed-point inputs far outside the table, and the wavetable grid alignment. *)
module TableRegressionTest = struct
  let run _context =
    skip_if (not has_cpp) "no C++ compiler available" ;
    let fullfile = checkFile (in_test_directory "tables/tables_regression.vult") in
    let dir = makeTestDir "tables_regression" in
    let output = Filename.concat dir "tables_regression" in
    let args =
      Args.
        { test_arguments with
          files= [File fullfile]
        ; code= CppCode
        ; output= Some output
        ; force_write= true
        ; includes= in_test_directory "tables" :: in_test_directory "passes" :: includes }
    in
    let results = Driver.Cli.driver args in
    let () =
      CCList.iter
        (fun result ->
          match result with
          | Args.Errors errors ->
              assert_failure (Error.reportErrors errors)
          | result ->
              showResult args result )
        results
    in
    let main_file = in_test_directory "tables/tables_regression_main.cpp" in
    let runtime = in_test_directory "../runtime" in
    let exe = Filename.concat dir "tables_regression_check" in
    let cmd = Printf.sprintf "c++ -std=c++11 -O0 -I%s -I%s %s %s/vultin.cpp -o %s" runtime dir main_file dir exe in
    if Sys.command cmd <> 0 then assert_failure "Failed to build the table regression checks" ;
    if Sys.command exe <> 0 then assert_failure "The table regression checks failed"

  (* A table function that is not finite at a sampled point must be reported with the function
     name and the point. Whether the singularity is sampled depends on the table size, so the
     diagnostic is the only thing pointing at the offending function. *)
  let runNonFinite _context =
    let fullfile = checkFile (in_test_directory "tables/non_finite.vult") in
    let dir = makeTestDir "tables_non_finite" in
    let output = Filename.concat dir "non_finite" in
    let args =
      Args.
        { test_arguments with
          files= [File fullfile]
        ; code= CppCode
        ; output= Some output
        ; force_write= true
        ; includes= in_test_directory "tables" :: includes }
    in
    let messages =
      Driver.Cli.driver args
      |> CCList.filter_map (fun result ->
          match result with Args.Errors errors -> Some (Error.reportErrors errors) | _ -> None )
      |> String.concat "\n"
    in
    let contains sub = CCString.mem ~sub messages in
    if not (contains "diverges" && contains "not finite at x = 0") then
      assert_failure ("Unexpected diagnostic for a non finite table:\n" ^ messages)

  let get () = "tables" >::: ["regression" >:: run; "non_finite" >:: runNonFinite]
end

type compiler = Node | Native

let callCompilerIn (dir : string) (file : string) : unit =
  let basename = Filename.chop_extension (Filename.basename file) in
  let cmd =
    Printf.sprintf "gcc -std=c++11 -O0 -Werror -Wno-write-strings -Wconversion -I%s -I%s -c %s -o %s"
      (in_test_directory "../runtime")
      (in_test_directory "../examples/cmake/pd-deps")
      file basename
  in
  if runInDir dir cmd <> 0 then assert_failure ("Failed to compile " ^ file)

let compileCppFile ext (dir : string) (file : string) : unit =
  let output = Filename.chop_extension (Filename.basename file) in
  assert_bool "No code generated" (Sys.file_exists (Filename.concat dir (output ^ ext))) ;
  callCompilerIn dir (output ^ ext) ;
  callCompilerIn dir "vultin.cpp"

(* Links the generated Pure Data external against the API stubs and runs its setup,
   instantiating every registered class. This catches undefined symbols (the compile step
   alone cannot) and exercises the registration and constructor paths. *)
let linkAndRunPd (filename : string) : unit =
  let dir = Filename.dirname filename in
  let base = Filename.chop_extension (Filename.basename filename) in
  let cmd =
    Printf.sprintf "c++ -std=c++11 -O0 -DPD -DVULT_TEST_SETUP=%s_setup -I%s -I. %s.cpp vultin.cpp %s -o %s_smoke" base
      (in_test_directory "../examples/cmake/pd-deps")
      base
      (in_test_directory "templates/pd_stubs.cpp")
      base
  in
  if runInDir dir cmd <> 0 then assert_failure ("Failed to link the pd external " ^ base) ;
  if runInDir dir ("./" ^ base ^ "_smoke > /dev/null") <> 0 then
    assert_failure ("The pd external smoke test failed for " ^ base)

(** Generates multi-module examples with -split-files and compiles every produced file. The
    per-module headers must include the headers of the modules they depend on (computed from the
    final program, since elaboration can create dependencies that are not visible in the source
    imports), otherwise the individual files do not compile. *)
module SplitCompileTest = struct
  let run ~(split : bool) ~(prefix : string option) (file : string) context =
    skip_if (not has_cpp) "no C++ compiler available" ;
    Sys.chdir initial_dir ;
    let fullfile = checkFile (in_test_directory ("../examples/" ^ file)) in
    let name = Filename.chop_extension (Filename.basename file) in
    let variant = (if split then "split_" else "single_") ^ CCOption.get_or ~default:"" prefix in
    let outdir = in_tmp_dir (variant ^ name) in
    let () = if Sys.command ("mkdir -p " ^ outdir) <> 0 then assert_failure ("failed to create " ^ outdir) in
    let args =
      Args.
        { test_arguments with
          files= [File fullfile]
        ; code= CppCode
        ; split
        ; output_prefix= prefix
        ; force_write= update_test context
        ; includes
        ; output= Some (Filename.concat outdir "engine") }
    in
    let results = Driver.Cli.driver args in
    let () =
      CCList.iter
        (fun result ->
          match result with
          | Args.Errors errors ->
              assert_failure (Error.reportErrors errors)
          | result ->
              showResult args result )
        results
    in
    let cpp_files = Sys.readdir outdir |> Array.to_list |> CCList.filter (fun f -> Filename.check_suffix f ".cpp") in
    (* in split mode: at least one module file, the aggregated file and the runtime *)
    let () = if split then assert_bool "the code was not split in multiple files" (CCList.length cpp_files > 3) in
    let () =
      (* the module files must carry the prefix so two programs can share a directory *)
      match (split, prefix) with
      | true, Some prefix ->
          let unprefixed f = f <> "vultin.cpp" && f <> "engine.cpp" && not (CCString.prefix ~pre:prefix f) in
          assert_bool "the module files are not prefixed" (not (CCList.exists unprefixed cpp_files))
      | _ ->
          ()
    in
    CCList.iter (callCompilerIn outdir) cpp_files

  let get files =
    "split"
    >::: CCList.flat_map
           (fun file ->
             let name = Filename.basename file in
             [ name >:: run ~split:true ~prefix:None file
             ; name ^ ".prefix" >:: run ~split:true ~prefix:(Some "pfx_") file
             ; name ^ ".single.prefix" >:: run ~split:false ~prefix:(Some "pfx_") file ] )
           files
end

(** Generates code with -shorten: the internal functions, types and members get generated names
    while the roots, the root context and its members keep theirs, and the result must still
    compile. Without roots the flag is an
    error, since every function would be renamed. *)
module ShortenTest = struct
  let generate ~(roots : string list) (outdir : string) : Args.output list =
    let fullfile = checkFile (in_test_directory "../examples/filters/ladder.vult") in
    let args =
      Args.
        { test_arguments with
          files= [File fullfile]
        ; code= CppCode
        ; shorten= true
        ; roots
        ; force_write= true
        ; includes
        ; output= Some (Filename.concat outdir "ladder") }
    in
    let results = Driver.Cli.driver args in
    CCList.iter (fun result -> match result with Args.Errors _ -> () | result -> showResult args result) results ;
    results

  let failsWithoutRoots _context =
    let results = generate ~roots:[] (in_tmp_dir "shorten_no_roots") in
    let is_error result = match result with Args.Errors _ -> true | _ -> false in
    assert_bool "-shorten without roots must be an error" (CCList.exists is_error results)

  let renamesInternalNames _context =
    skip_if (not has_cpp) "no C++ compiler available" ;
    Sys.chdir initial_dir ;
    let outdir = in_tmp_dir "shorten" in
    let () = if Sys.command ("mkdir -p " ^ outdir) <> 0 then assert_failure ("failed to create " ^ outdir) in
    let results = generate ~roots:["Ladder.process"] outdir in
    CCList.iter
      (fun result -> match result with Args.Errors errors -> assert_failure (Error.reportErrors errors) | _ -> ())
      results ;
    let header = CCIO.with_in (Filename.concat outdir "ladder.h") CCIO.read_all in
    let contains sub = CCString.mem ~sub header in
    assert_bool "the root was renamed" (contains "Ladder_process(") ;
    assert_bool "the root companions were renamed" (contains "Ladder_noteOn(" && contains "Ladder_process_type_init(") ;
    assert_bool "an internal function kept its name" (not (contains "Ladder_heun(")) ;
    assert_bool "no generated function name" (contains "f0(") ;
    assert_bool "an internal member kept its name" (not (contains "pre_x")) ;
    assert_bool "no generated member name" (contains "_ctx.m0") ;
    assert_bool "a member of the root context was renamed" (contains "t2 inst_") ;
    assert_bool "an internal type kept its name" (not (contains "Ladder_heun_type")) ;
    assert_bool "no generated type companion" (contains "t0_init(") ;
    callCompilerIn outdir "ladder.cpp"

  let get () = "shorten" >::: ["renames_internal_names" >:: renamesInternalNames; "requires_roots" >:: failsWithoutRoots]
end

module CliTest = struct
  let checkJsFile (dir : string) (file : string) : unit =
    let output = Filename.chop_extension (Filename.basename file) in
    assert_bool "No code generated" (Sys.file_exists (Filename.concat dir (output ^ ".js"))) ;
    let cmd = "node -c " ^ output ^ ".js" in
    if runInDir dir cmd <> 0 then assert_failure ("Failed to check " ^ file)

  let checkLuaFile (dir : string) (file : string) : unit =
    let output = Filename.chop_extension (Filename.basename file) in
    assert_bool "No code generated" (Sys.file_exists (Filename.concat dir (output ^ ".lua"))) ;
    let cmd = "luajit -bl " ^ output ^ ".lua > " ^ output ^ ".b" in
    if runInDir dir cmd <> 0 then assert_failure ("Failed to check " ^ file) ;
    Sys.remove (Filename.concat dir (output ^ ".b"))

  let checkJuliaFile (dir : string) (file : string) : unit =
    let output = Filename.chop_extension (Filename.basename file) in
    assert_bool "No code generated" (Sys.file_exists (Filename.concat dir (output ^ ".jl"))) ;
    let cmd = "julia --check-bounds=no --compile=min --optimize=0 " ^ output ^ ".jl > " ^ output ^ ".out 2>&1" in
    if runInDir dir cmd <> 0 then assert_failure ("Failed to check " ^ file) ;
    Sys.remove (Filename.concat dir (output ^ ".out"))

  let checkPythonFile (dir : string) (file : string) : unit =
    let output = Filename.chop_extension (Filename.basename file) in
    assert_bool "No code generated" (Sys.file_exists (Filename.concat dir (output ^ ".py"))) ;
    let cmd = "python3 -m py_compile " ^ output ^ ".py" in
    if runInDir dir cmd <> 0 then assert_failure ("Failed to check " ^ file)

  let checkWLFile (dir : string) (file : string) : unit =
    let output = Filename.chop_extension (Filename.basename file) in
    assert_bool
      ("No code generated for file " ^ output ^ ".wl")
      (Sys.file_exists (Filename.concat dir (output ^ ".wl"))) ;
    let cmd = "wolframscript -f " ^ output ^ ".wl" in
    if runInDir dir cmd <> 0 then assert_failure ("Failed to check " ^ file)

  let getFlags code_type =
    match code_type with
    | "fixed" ->
        ("-code cpp -real fixed", [(".cpp", ".cpp.fixed.base"); (".h", ".h.fixed.base")])
    | "float" ->
        ("-code cpp", [(".cpp", ".cpp.float.base"); (".h", ".h.float.base")])
    | "c" ->
        ("-code c", [(".c", ".c.float.base"); (".h", ".h.float.base")])
    | "js" ->
        ("-code js", [(".js", ".js.base")])
    | "lua" ->
        ("-code lua", [(".lua", ".lua.base")])
    | "julia" ->
        ("-code julia", [(".jl", ".jl.base")])
    | "python" ->
        ("-code python", [(".py", ".py.base")])
    | "wl" ->
        ("-code wl", [(".wl", ".wl.base")])
    | "java" ->
        ("-code java -java-prefix vult.com", [(".java", ".java.base")])
    | _ ->
        failwith "Unknown target to run test"

  let testDirFor (compiler : compiler) (fullfile : string) code_type =
    let base = Filename.chop_extension (Filename.basename fullfile) in
    let suffix = match compiler with Node -> ".node" | Native -> "" in
    (makeTestDir (base ^ "." ^ code_type ^ suffix), base)

  let callVultCli (compiler : compiler) (fullfile : string) code_type =
    let dir, base = testDirFor compiler fullfile code_type in
    let basefile = Filename.concat dir base in
    let flags, ext = getFlags code_type in
    let includes_flags = CCList.map (fun a -> "-i " ^ a) includes |> String.concat " " in
    let flags = flags ^ " " ^ includes_flags in
    let vultc = if compiler = Node then "node ./vult.js" else "./_build/default/src/vult.exe" in
    let cmd = vultc ^ " -test " ^ flags ^ " -o " ^ basefile ^ " " ^ fullfile in
    let generated_files =
      match Sys.command cmd with
      | 0 ->
          CCList.map (fun e -> (basefile ^ fst e, basefile ^ snd e)) ext
      | _ ->
          assert_failure "failed to call the compiler"
      | exception _ ->
          assert_failure "failed to call the compiler in a bad way"
    in
    let () =
      match code_type with
      | "fixed" | "float" ->
          compileCppFile ".cpp" dir fullfile
      | "c" ->
          compileCppFile ".c" dir fullfile
      | "js" ->
          if has_node then checkJsFile dir fullfile
      | "lua" ->
          if has_lua then checkLuaFile dir fullfile
      | "julia" ->
          if has_julia then checkJuliaFile dir fullfile
      | "python" ->
          if has_python then checkPythonFile dir fullfile
      | "wl" ->
          if has_wl then checkWLFile dir fullfile
      | _ ->
          ()
    in
    generated_files

  let callVultInternal (compiler : compiler) (fullfile : string) code_type =
    let dir, base = testDirFor compiler fullfile code_type in
    let basefile = Filename.concat dir base in
    let args = Args.{test_arguments with includes; test_mode= true} in
    let args, ext =
      match code_type with
      | "fixed" ->
          ({args with code= CppCode; real= Fixed}, [(".cpp", ".cpp.fixed.base"); (".h", ".h.fixed.base")])
      | "float" ->
          ({args with code= CppCode}, [(".cpp", ".cpp.float.base"); (".h", ".h.float.base")])
      | "js" ->
          ({args with code= JSCode}, [(".js", ".js.base")])
      | "lua" ->
          ({args with code= LuaCode}, [(".lua", ".lua.base")])
      | "julia" ->
          ({args with code= JuliaCode}, [(".jl", ".jl.base")])
      | "python" ->
          ({args with code= PythonCode}, [(".py", ".py.base")])
      | "java" ->
          ({args with code= JavaCode; java_prefix= Some "vult.com"}, [(".java", ".java.base")])
      | _ ->
          failwith "Unknown target to run test"
    in
    let args = {args with output= Some basefile; files= [File fullfile]} in
    let results = Driver.Cli.driver args in
    let () = CCList.iter (showResult args) results in
    let generated_files = CCList.map (fun e -> (basefile ^ fst e, basefile ^ snd e)) ext in
    generated_files

  let callVult context (compiler : compiler) (fullfile : string) code_type =
    if internal_test context then callVultInternal compiler fullfile code_type
    else callVultCli compiler fullfile code_type

  let process context (compiler : compiler) (fullfile : string) code_type =
    try callVult context compiler fullfile code_type
    with Error.Errors errors ->
      let msg = Error.reportErrors errors in
      assert_failure msg

  let run (file : string) use_node real_type context : unit =
    Sys.chdir initial_dir ;
    let fullfile = checkFile (in_test_directory ("../examples/" ^ file)) in
    let generated_files = process context use_node fullfile real_type in
    let files_content =
      CCList.map (readOutputAndReference (update_test context) (in_test_directory "code")) generated_files
    in
    assert_bool "No code generated" (files_content <> []) ;
    CCList.iter
      (fun (current, reference) ->
        assert_equal ~cmp:Diff.compare ~msg:("Generating file " ^ fullfile)
          ~pp_diff:(fun ff (a, b) -> Format.fprintf ff "\n%s" (Diff.lineDiff file a b))
          reference current )
      files_content

  let get files use_node real_type =
    "cli" >::: CCList.map (fun file -> Filename.basename file ^ "." ^ real_type >:: run file use_node real_type) files
end

module Templates = struct
  let tryCompile (args : Args.args) generated_files =
    match (args.template, args.code, generated_files) with
    | Some "pd", CppCode, (filename, _) :: _ ->
        compileCppFile ".cpp" (Filename.dirname filename) filename ;
        linkAndRunPd filename
    | _ ->
        ()

  let callVult template (fullfile : string) code_type =
    let basefile = Filename.chop_extension (Filename.basename fullfile) in
    let moduleName = String.capitalize_ascii basefile in
    let dir = makeTestDir (basefile ^ "." ^ code_type ^ "." ^ template) in
    let output = Filename.concat dir basefile in
    let roots =
      match (code_type, template) with
      | "js", _ ->
          []
      | _, "vcv-prototype" ->
          []
      | _, "pd" ->
          (* the pd objects are selected with the @[pdtilde]/@[pd] tags, which are roots *)
          []
      | _ ->
          [moduleName ^ ".process"]
    in
    let args = Args.{test_arguments with includes; roots} in
    let args, ext =
      match code_type with
      | "fixed" ->
          ( {args with template= Some template; code= CppCode; real= Fixed}
          , [(".cpp", ".cpp.fixed.base." ^ template); (".h", ".h.fixed.base." ^ template)] )
      | "float" ->
          ( {args with template= Some template; code= CppCode}
          , [(".cpp", ".cpp.float.base." ^ template); (".h", ".h.float.base." ^ template)] )
      | "java" ->
          ( {args with template= Some template; code= JavaCode; java_prefix= Some "vult.com"}
          , [(".java", ".java.base." ^ template)] )
      | "js" ->
          ({args with template= Some template; code= JSCode}, [(".js", ".js.base." ^ template)])
      | "lua" ->
          ({args with template= Some template; code= LuaCode}, [(".lua", ".lua.base." ^ template)])
      | "julia" ->
          ({args with template= Some template; code= JuliaCode}, [(".jl", ".jl.base." ^ template)])
      | _ ->
          failwith "Unknown target to run test"
    in
    let args = {args with output= Some output; files= [File fullfile]} in
    let results = Driver.Cli.driver args in
    let () = CCList.iter (showResult args) results in
    let generated_files = CCList.map (fun e -> (output ^ fst e, output ^ snd e)) ext in
    let () = tryCompile args generated_files in
    generated_files

  let process _context template (fullfile : string) code_type =
    try callVult template fullfile code_type
    with Error.Errors errors ->
      let msg = Error.reportErrors errors in
      assert_failure msg

  let run (file : string) template real_type context : unit =
    Sys.chdir initial_dir ;
    let fullfile = checkFile (in_test_directory ("templates/" ^ file)) in
    let generated_files = process context template fullfile real_type in
    let files_content =
      CCList.map (readOutputAndReference (update_test context) (in_test_directory "code")) generated_files
    in
    assert_bool "No code generated" (files_content <> []) ;
    CCList.iter
      (fun (current, reference) ->
        assert_equal ~cmp:Diff.compare ~msg:("Generating file " ^ fullfile)
          ~pp_diff:(fun ff (a, b) -> Format.fprintf ff "\n%s" (Diff.lineDiff file a b))
          reference current )
      files_content

  let get files template real_type =
    "template"
    >::: CCList.map
           (fun file -> Filename.basename file ^ "." ^ real_type ^ "_" ^ template >:: run file template real_type)
           files
end

module InterpretPerf = struct
  let run file _context =
    let fullfile = checkFile (in_test_directory ("perf/" ^ file)) in
    let moduleName file = Filename.basename file |> Filename.chop_extension |> String.capitalize_ascii in
    let module_name = moduleName fullfile in
    let code =
      {%pla|fun run() {
   val sample = 0;
   val out = 0.0;
   while (sample < 100) {
      out = <#module_name#s>.process(0.0);
      sample = sample + 1;
   }
   return out;
}|}
      |> Pla.print
    in
    let args =
      Args.
        { test_arguments with
          files= [Code ("intepret.vult", code)]
        ; eval= Some "Intepret.run()"
        ; includes= in_test_directory "perf" :: includes }
    in
    let results = Driver.Cli.driver args in
    CCList.iter
      (fun result -> match result with Args.Errors errors -> assert_failure (Error.reportErrors errors) | _ -> ())
      results

  let get files = "run" >::: CCList.map (fun file -> Filename.basename file >:: run file) files
end

module Interpret = struct
  let run file expected _context =
    let fullfile = checkFile (in_test_directory ("interpreter/" ^ file)) in
    let moduleName file = Filename.basename file |> Filename.chop_extension |> String.capitalize_ascii in
    let args =
      Args.
        { test_arguments with
          files= [File fullfile]
        ; eval= Some (moduleName fullfile ^ ".main()")
        ; includes= in_test_directory "interpreter" :: includes }
    in
    let results = Driver.Cli.driver args in
    let got_result = ref false in
    CCList.iter
      (fun result ->
        match result with
        | Args.Errors errors ->
            assert_failure (Error.reportErrors errors)
        | Args.EvalResult value ->
            got_result := true ;
            let expected_str = string_of_int expected in
            if String.equal value expected_str then ()
            else assert_failure (Printf.sprintf "Evaluation returned %s but %s was expected" value expected_str)
        | _ ->
            () )
      results ;
    if not !got_result then assert_failure "The evaluation produced no result"

  let get files = "run" >::: CCList.map (fun (file, expected) -> Filename.basename file >:: run file expected) files
end

module EvalGenericTest = struct
  (* Generic functions called directly in the evaluated expression must be elaborated:
     they either reuse a specialization the program created or instantiate a new one *)
  let run file expression expected _context =
    let fullfile = checkFile (in_test_directory ("interpreter/" ^ file)) in
    let args =
      Args.
        { test_arguments with
          files= [File fullfile]
        ; eval= Some expression
        ; includes= in_test_directory "interpreter" :: includes }
    in
    let results = Driver.Cli.driver args in
    let got = ref None in
    CCList.iter
      (fun result ->
        match result with
        | Args.Errors errors ->
            assert_failure (Error.reportErrors errors)
        | Args.EvalResult v ->
            got := Some v
        | _ ->
            () )
      results ;
    match !got with
    | Some v ->
        assert_equal ~printer:(fun s -> s) expected v
    | None ->
        assert_failure "The evaluation produced no result"

  let get () =
    "eval_generics"
    >::: [ "reused_specialization" >:: run "type_intrinsics.vult" "Type_intrinsics.get_max(0)" "2147483647"
         ; "new_specialization" >:: run "generics_comprehensive.vult" "Generics_comprehensive.change(true)" "true"
         ; "user_function_named_as_specialization" >:: run "eval_spec_reuse.vult" "Eval_spec_reuse.g(1.5)" "1.5"
         ; "companion_of_reused_specialization"
           >:: run "eval_spec_reuse.vult" "Eval_spec_reuse.g(1) + Eval_spec_reuse.g_get()" "8"
         ; "companion_before_reused_specialization"
           >:: run "eval_spec_reuse.vult" "Eval_spec_reuse.g_get() + Eval_spec_reuse.g(2)" "9" ]
end

(* Unit tests of the unification used by the type inference *)
module SubstTest = struct
  open Core.Typed
  module Subst = Core.Subst

  let loc = Util.Loc.default

  (* The types of a test are numbered by the substitution they are unified in *)
  let fresh (s : Subst.t) (make : type_ fresh) : Subst.t * type_ = Subst.fresh s make

  let printed (s : Subst.t) (t : type_) : string = Pla.print (Subst.printType s t)

  (* Unifies the two types and checks the resolution of [t] *)
  let assertResolvesTo (s : Subst.t) (expected : string) (t1 : type_) (t2 : type_) (t : type_) =
    match Subst.unify s t1 t2 with
    | Some s ->
        assert_equal ~printer:(fun s -> s) expected (printed s t)
    | None ->
        assert_failure "The types should unify"

  (* Whether the types created by the two makers unify *)
  let unifies (make1 : type_ fresh) (make2 : type_ fresh) : bool =
    let s, t1 = fresh (Subst.empty ()) make1 in
    let s, t2 = fresh s make2 in
    Option.is_some (Subst.unify s t1 t2)

  let test_same_type _ = assert_bool "int = int" (unifies (C.int ~loc) (C.int ~loc))

  let test_different_types _ = assert_bool "int <> real" (not (unifies (C.int ~loc) (C.real ~loc)))

  let test_unbound_binds _ =
    let s, v = fresh (Subst.empty ()) (C.unbound loc) in
    let s, int = fresh s (C.int ~loc) in
    assertResolvesTo s "int" v int v

  let test_option_picks_alternative _ =
    let s, opt = fresh (Subst.empty ()) (C.num loc) in
    let s, real = fresh s (C.real ~loc) in
    assertResolvesTo s "real" opt real opt

  let test_option_rejects_type _ = assert_bool "num <> bool" (not (unifies (C.num loc) (C.bool ~loc)))

  let test_options_intersect _ =
    let s, num = fresh (Subst.empty ()) (C.num loc) in
    let s, freal = fresh s (C.freal_type ~loc ()) in
    assertResolvesTo s "(real|fix16)" num freal num

  let test_nested_variable _ =
    let s, v = fresh (Subst.empty ()) (C.unbound loc) in
    let s, size = fresh s (C.size 3) in
    let s, arr = fresh s (C.array ~size v) in
    let s, real = fresh s (C.real ~loc) in
    let s, real_arr = fresh s (C.array ~size real) in
    assertResolvesTo s "array(real, 3)" arr real_arr arr

  let test_occurs_check _ =
    let s, v = fresh (Subst.empty ()) (C.unbound loc) in
    let s, arr = fresh s (C.array v) in
    assert_bool "a = array(a) fails" (Option.is_none (Subst.unify s v arr))

  (* A failed unification leaves the substitution as it was *)
  let test_failure_does_not_bind _ =
    let s, v = fresh (Subst.empty ()) (C.unbound loc) in
    let s, int = fresh s (C.int ~loc) in
    let s, t1 = fresh s (C.tuple [v; int]) in
    let s, real = fresh s (C.real ~loc) in
    let s, bool = fresh s (C.bool ~loc) in
    let s, t2 = fresh s (C.tuple [real; bool]) in
    assert_bool "the tuples do not unify" (Option.is_none (Subst.unify s t1 t2)) ;
    assert_equal ~printer:(fun s -> s) "_" (printed s v)

  (* Versions extended from the same substitution are independent of each other *)
  let test_branches_are_independent _ =
    let base, v = fresh (Subst.empty ()) (C.unbound loc) in
    let s_int, int = fresh base (C.int ~loc) in
    let s_real, real = fresh base (C.real ~loc) in
    match (Subst.unify s_int v int, Subst.unify s_real v real) with
    | Some with_int, Some with_real ->
        (* Reading them alternately moves the persistent arrays back and forth *)
        for _ = 1 to 3 do
          assert_equal ~printer:(fun s -> s) "int" (printed with_int v) ;
          assert_equal ~printer:(fun s -> s) "real" (printed with_real v) ;
          assert_equal ~printer:(fun s -> s) "_" (printed base v)
        done
    | _ ->
        assert_failure "The types should unify"

  (* Typechecking returns an environment that can be extended in different ways: a guess can be tried
     and discarded by continuing with the original environment *)
  let test_environment_backtracking _ =
    let parsed = Pparser.Parse.parseString (Some "Guess.vult") "fun id(x) { return x; }" in
    let env, _ = Core.Typechecking.typecheck test_arguments [parsed] in
    let env, f = Core.Env.lookFunctionCall (Core.Env.enterModule env "Guess") {id= "id"; n= None; loc} loc in
    let arg_t = CCList.hd (fst f.t) in
    let guess (s : Subst.t) (make : type_ fresh) =
      let s, t = fresh s make in
      Subst.unify s arg_t t
    in
    match (guess env.subst (C.int ~loc), guess env.subst (C.real ~loc)) with
    | Some as_int, Some as_real ->
        assert_equal ~printer:(fun s -> s) "int" (printed as_int arg_t) ;
        assert_equal ~printer:(fun s -> s) "real" (printed as_real arg_t) ;
        assert_equal ~printer:(fun s -> s) "_" (printed env.subst arg_t) ;
        (* A failed guess leaves the environment usable as it was *)
        assert_bool "int <> real after guessing int" (Option.is_none (guess as_int (C.real ~loc))) ;
        assert_equal ~printer:(fun s -> s) "_" (printed env.subst arg_t)
    | _ ->
        assert_failure "Both guesses should unify"

  let get () =
    "subst"
    >::: [ "branches_are_independent" >:: test_branches_are_independent
         ; "environment_backtracking" >:: test_environment_backtracking
         ; "same_type" >:: test_same_type
         ; "different_types" >:: test_different_types
         ; "unbound_binds" >:: test_unbound_binds
         ; "option_picks_alternative" >:: test_option_picks_alternative
         ; "option_rejects_type" >:: test_option_rejects_type
         ; "options_intersect" >:: test_options_intersect
         ; "nested_variable" >:: test_nested_variable
         ; "occurs_check" >:: test_occurs_check
         ; "failure_does_not_bind" >:: test_failure_does_not_bind ]
end

module RenderTest = struct
  let test_sine_wave_render _context =
    (* Test parameters *)
    let sample_rate = 1000 in
    let duration = 1.0 in
    (* 1 second = 1000 samples *)
    let tolerance = 0.005 in
    (* 0.5% tolerance for floating point comparison and rounding errors *)
    (* Generate unique temp file name *)
    let temp_file = in_tmp_dir "test_render_sine.wav" in
    (* Create Vult code for sine wave generation using a phasor *)
    (* This generates a 1 Hz sine wave (1000 samples = 1 complete period) *)
    let vult_content =
      {|
fun main() : real {
    mem phase;
    val result = 0.5 * sin(2.0 * 3.14159265359 * phase);  // Scale to -0.5 to 0.5
    phase = phase + 1.0 / 1000.0;  // 1 Hz at 1000 Hz sample rate
    if (phase >= 1.0) {
        phase = phase - 1.0;
    }
    return result;
}
|}
    in
    let vult_file = in_tmp_dir "test_sine.vult" in
    (* Write test Vult file *)
    FileIO.write vult_file vult_content |> ignore ;
    (* Prepare render arguments *)
    let render_tag =
      Printf.sprintf "render(file=\"%s\", samplerate=%d, time=%f, exp=\"Test_sine.main()\")" temp_file sample_rate
        duration
    in
    let args = Args.{test_arguments with files= [File vult_file]; render= Some render_tag} in
    (* Execute rendering *)
    let results = Driver.Cli.driver args in
    (* Check for errors first *)
    CCList.iter (function Args.Errors errors -> assert_failure (Error.reportErrors errors) | _ -> ()) results ;
    (* Verify audio file was created successfully *)
    let audio_rendered = CCList.exists (function Args.AudioRendered _ -> true | _ -> false) results in
    assert_bool "Audio rendering should complete successfully" audio_rendered ;
    (* Read back the generated WAV file *)
    match Util.WaveFile.read temp_file with
    | Error msg ->
        assert_failure ("Failed to read generated WAV file: " ^ msg)
    | Ok wave_data -> (
        (* Verify basic properties *)
        assert_equal ~msg:"Should have 1 channel" 1 wave_data.channels ;
        assert_equal ~msg:"Should have 1000 samples" 1000 wave_data.samples ;
        (* Get the audio data *)
        let samples = wave_data.data.(0) in
        (* Generate expected values for all 1000 samples *)
        let expected_values =
          List.init 1000 (fun i ->
              (* Calculate expected sine value for each sample *)
              let phase = float_of_int i /. 1000.0 in
              0.5 *. sin (2.0 *. 3.14159265359 *. phase) )
          (* Scaled to match the generated wave *)
        in
        (* Verify all sample points *)
        List.iteri
          (fun i expected ->
            let actual = samples.(i) in
            let diff = abs_float (actual -. expected) in
            if diff > tolerance then
              assert_failure
                (Printf.sprintf "Sample %d: expected %f, got %f (diff=%f > %f)" i expected actual diff tolerance) )
          expected_values ;
        (* Also verify key points with descriptive messages *)
        let key_points =
          [ (0, 0.0, "Start of sine wave")
          ; (250, 0.5, "Peak of sine wave")
          ; (500, 0.0, "Zero crossing")
          ; (750, -0.5, "Trough of sine wave")
          ; (999, 0.0, "End of period") ]
        in
        CCList.iter
          (fun (index, expected, description) ->
            let actual = samples.(index) in
            let diff = abs_float (actual -. expected) in
            assert_bool
              (Printf.sprintf "%s at sample %d: expected ~%f, got %f (diff=%f)" description index expected actual diff)
              (diff <= tolerance) )
          key_points ;
        (* Clean up temporary files *)
        ( try Sys.remove temp_file with _ -> () ) ;
        try Sys.remove vult_file with _ -> () )

  let get () = "render" >::: ["sine_wave" >:: test_sine_wave_render]
end

(* Helpers of the language server that convert between editor and compiler conventions *)
module LspTest = struct
  module L = Vult_lsp

  let test_uri _ =
    let path = "/home/me/my dir/a#b.vult" in
    let uri = L.Uri.of_path path in
    assert_equal ~printer:(fun s -> s) "file:///home/me/my%20dir/a%23b.vult" uri ;
    assert_equal ~printer:(fun s -> s) path (L.Uri.to_path uri) ;
    assert_equal
      ~printer:(fun s -> s)
      "C:/dir/a.vult"
      (L.Uri.to_path "file:///c%3A/dir/a.vult" |> String.capitalize_ascii)

  let test_normalize _ =
    let check expected path = assert_equal ~printer:(fun s -> s) expected (L.Path.normalize path) in
    check "/a/c.vult" "/a/b/../c.vult" ;
    check "/a/b.vult" "/a/./b.vult" ;
    check "../b.vult" "../b.vult" ;
    check "/b.vult" "/../b.vult"

  let test_utf16 _ =
    (* "ñ" uses 2 bytes and 1 UTF-16 unit, the emoji 4 bytes and 2 units *)
    let text = L.Text.of_string "x\n\xc3\xb1\xf0\x9f\x98\x80y" in
    assert_equal ~printer:string_of_int 3 (L.Text.utf16_of_byte text 1 6) ;
    assert_equal ~printer:string_of_int 6 (L.Text.byte_of_utf16 text 1 3) ;
    assert_equal ~printer:string_of_int 1 (L.Text.utf16_of_byte text 0 1)

  let test_identifier _ =
    let content = "fun f() { return Util.clip(x); }" in
    let id = L.Common.identifier_at content 0 23 in
    assert_equal (Some {L.Common.qualifier= Some "Util"; name= "clip"}) id ;
    assert_equal (Some {L.Common.qualifier= None; name= "Util"}) (L.Common.identifier_at content 0 18)

  let test_unused_warning _ =
    let diagnostics = L.Diagnostics.get_diagnostics "fun f(a : int) : int { return 1; }" "unused.vult" in
    let severity d = Yojson.Safe.Util.(d |> member "severity" |> to_int) in
    assert_equal
      ~printer:(fun l -> String.concat ", " (CCList.map string_of_int l))
      [L.Diagnostics.severity_warning] (CCList.map severity diagnostics)

  let test_table_warning _ =
    let codes text =
      L.Diagnostics.get_diagnostics text "table.vult"
      |> CCList.map (fun d -> Yojson.Safe.Util.(d |> member "code" |> to_string))
    in
    let table body = "fun f(x : real) : real @[table(min = 0.0, max = 1.0, size = 16)] { " ^ body ^ " }\n" in
    let check expected text = assert_equal ~printer:(String.concat ", ") expected (codes text) in
    let call = "fun g(x : real) : real { return f(clip(x, 0.0, 1.0e20)); }" in
    check ["table-input"] (table "return x * x;" ^ call) ;
    check [] (table "return clip(x, 0.0, 1.0);" ^ call) ;
    (* The function would run for too long outside of the table *)
    check [] (table "val y = x; while (y > 1.0) { y = y - 0.5; } return y;" ^ call) ;
    (* The value of the constant is never found *)
    let endless = "fun wait(n : int) : int { val i = 0; val k = 0; while (i < n) { k = k + 1; } return k; }\n" in
    let found = codes (endless ^ "constant c = wait(3);\n" ^ table "return x * real(c);" ^ call) in
    assert_bool "table-input" (not (CCList.mem ~eq:String.equal "table-input" found))

  let test_keep _ =
    let diagnostic line : Yojson.Safe.t =
      let position = `Assoc [("line", `Int line); ("character", `Int 0)] in
      `Assoc [("range", `Assoc [("start", position); ("end", position)])]
    in
    let check msg expected current =
      let kept = L.Diagnostics.keep ~previous:"a\nb\nc" ~current (CCList.map diagnostic [0; 1; 2]) in
      assert_equal ~msg ~printer:Yojson.Safe.to_string (`List (CCList.map diagnostic expected)) (`List kept)
    in
    check "same" [0; 1; 2] "a\nb\nc" ;
    check "changed line" [0; 2] "a\nx\nc" ;
    check "new line" [0; 1; 3] "a\nb\nx\nc" ;
    check "removed line" [0; 1] "a\nc" ;
    check "everything changed" [] "x"

  let get () =
    "lsp"
    >::: [ "uri" >:: test_uri
         ; "normalize" >:: test_normalize
         ; "utf16" >:: test_utf16
         ; "identifier" >:: test_identifier
         ; "unused_warning" >:: test_unused_warning
         ; "table_warning" >:: test_table_warning
         ; "keep" >:: test_keep ]
end

(* The options made for the tools that use the compiler: -run-tests, -sig, -format json and -guide *)
module ToolsTest = struct
  let print_lines = String.concat "\n"

  let args_for (name : string) (code : string) : Args.args =
    {test_arguments with files= [Code (name, code)]; includes= []}

  let run_tests ?(code_type = Args.NoCode) (code : string) : Args.test_result list =
    let isWarning = function Args.Warnings _ -> true | _ -> false in
    let results = Driver.Cli.driver {(args_for "Unit.vult" code) with run_tests= true; code= code_type} in
    match CCList.filter (fun result -> not (isWarning result)) results with
    | [TestResults results] ->
        results
    | _ ->
        assert_failure "Only the results of the tests were expected"

  let describe (result : Args.test_result) : string = result.test ^ ": " ^ Option.value ~default:"ok" result.failure

  let test_results _ =
    let code =
      {|fun count() { mem n; n = n + 1; return n; }
and first() @[test(expected = 0)] { return n; }
fun new_memory() @[test(expected = 1)] { return count(); }
fun same_memory() @[test(expected = 2)] { _ = c:count(); return c:count(); }
fun close() @[test(expected = 0.3333, tolerance = 0.001)] { return 1.0 / 3.0; }
fun far() @[test(expected = 0.3)] { return 1.0 / 4.0; }
fun invalid() @[test(expected = 0.0)] { val z = 0.0; return z / z; }
fun is_true() @[test] { return count() == 1; }
fun is_false() @[test] { return count() == 2; }
fun text() @[test(expected = "a")] { return "b"; }
fun outside() @[test(expected = 1)] { val a = [1, 2]; val i = 2; return a[i]; }|}
    in
    let expected =
      [ "Unit.first: ok"
      ; "Unit.new_memory: ok"
      ; "Unit.same_memory: ok"
      ; "Unit.close: ok"
      ; "Unit.far: expected 0.3 (tolerance 1e-06) but got 0.25"
      ; "Unit.invalid: expected 0. (tolerance 1e-06) but got nan. The first NaN is the result of 0 / 0 (Unit.vult:7)"
      ; "Unit.is_true: ok"
      ; "Unit.is_false: expected true but got false"
      ; "Unit.text: expected \"a\" but got \"b\""
      ; "Unit.outside: runtime error: The index is 2 here, out of range: the size of the array is 2 (Unit.vult:11)" ]
    in
    assert_equal ~printer:print_lines expected (CCList.map describe (run_tests code))

  let checked_code =
    {|fun half(x : real) : real { return sqrt(x - 2.0) / x; }
fun get(a : array(real, 3), i : int) : real { return a[i]; }
fun read(i : int) : real { val a = [1.0, 2.0, 3.0]; return get(a, i); }
fun write(i : int) : real { mem a : array(real, 4); a[i] = 1.0; return a[0]; }
fun get_list(i : int) : real { val l : list(real); list_append(l, 1.0); return list_get(l, i); }
fun square(x : real) : real @[table(min = 0.0, max = 1.0, size = 16)] { return x * x; }
fun squares() : real { return square(0.5) + square(2.0); }
fun saturates(x : real) : real @[table(min = -4.0, max = 4.0, size = 128)] { return tanh(x); }
fun intended(x : real) : real @[table(min = 0.0, max = 1.0, size = 16, bound_check = true)] { return x * x; }
fun unchecked(x : real) : real @[table(min = 0.0, max = 1.0, size = 16, bound_check = false)] { return x * x; }
fun sloped(x : real) : real @[table(min = 0.0, max = 1.0, size = 16, order = 1)] { return x * x; }
fun guarded(x : real) : real { val y = half(x); return if not(abs(y) < 1.0e30) then 0.0 else y; }
constant nine = square(3.0);
fun constant_table() : real { return nine; }
fun decay(x : real) : real { mem y; y = y * 0.5 + log(x); return y; }
fun samples() : real { _ = d:decay(1.0); _ = d:decay(-1.0); return d:decay(1.0); }
fun noise() : real { return sqrt(random() - 2.0); }|}

  (* The problems found while an expression is evaluated, with the lines of the calls, and its value *)
  let evaluate (expression : string) : string list =
    let describe (loc : Loc.t) ({msg; code; notes; _} : Error.problem) =
      let lines = CCList.map (fun (note : Error.note) -> string_of_int (Loc.line note.note_loc)) notes in
      Printf.sprintf "%s %i<%s: %s" (Error.codeName code) (Loc.line loc) (String.concat "," lines) msg
    in
    let output = function
      | Args.Warnings warnings ->
          CCList.map (fun (w : Error.warning) -> describe w.loc w.problem) warnings
      | Args.Errors errors ->
          let print = function Error.PointedError (loc, problem) -> describe loc problem | SimpleError msg -> msg in
          CCList.map print errors
      | Args.EvalResult value ->
          [value]
      | _ ->
          []
    in
    CCList.concat_map output (Driver.Cli.driver {(args_for "Run.vult" checked_code) with eval= Some expression})

  let test_run_checks _ =
    let check expression expected = assert_equal ~msg:expression ~printer:print_lines expected (evaluate expression) in
    let index line calls index size =
      [ Printf.sprintf
          "index-out-of-range %i<%s: Runtime error: The index is %i here, out of range: the size of the array is %i."
          line calls index size ]
    in
    let table name input rest value =
      [ Printf.sprintf "table-input 1<: The input of the table 'Run.%s' is %g here, but its range is 0 to 1%s." name
          input rest
      ; value ]
    in
    check "Run.read(5)" (index 2 "3,1" 5 3) ;
    check "Run.write(-1)" (index 4 "1" (-1) 4) ;
    check "Run.get_list(1)" (index 5 "1" 1 1) ;
    check "Run.get_list(-1)" (index 5 "1" (-1) 1) ;
    check "Run.half(1.0)"
      ["not-a-number 1<1: The result has NaN. The first one is here: sqrt(-1) is not a number."; "nan"] ;
    check "Run.samples()"
      ["not-a-number 15<16,1: The result has NaN. The first one is here: log(-1) is not a number."; "nan"] ;
    check "Run.square(3.0)" (table "square" 3.0 ": the generated code returns 1 instead of 9" "9.") ;
    check "Run.sloped(2.0)" (table "sloped" 2.0 ": the generated code returns 2.9375 instead of 4" "4.") ;
    check "Run.unchecked(1.5)" (table "unchecked" 1.5 " and it has 'bound_check = false'" "2.25") ;
    check "Run.squares()"
      [ "table-input 7<1: The input of the table 'Run.square' is 2 here, but its range is 0 to 1: the generated code \
         returns 1 instead of 4."
      ; "4.25" ]

  (* The values that are handled by the program, or that are the same in the generated code *)
  let test_run_checks_valid _ =
    let check expression expected =
      assert_equal ~msg:expression ~printer:print_lines [expected] (evaluate expression)
    in
    check "Run.saturates(50.0)" "1." ;
    check "Run.intended(5.0)" "25." ;
    check "Run.square(1.0)" "1." ;
    check "Run.guarded(1.0)" "0." ;
    check "Run.constant_table()" "9."

  (* The calls are at the same position of two files *)
  let test_run_checks_files _ =
    let table = "fun square(x : real) : real @[table(min = 0.0, max = 1.0, size = 16)] { return x * x; }" in
    let files =
      [ Args.Code ("Curve.vult", table)
      ; Args.Code ("Low.vult", "fun f() : real { return Curve.square(2.0); }")
      ; Args.Code ("Top.vult", "fun f() : real { return Curve.square(3.0); }") ]
    in
    let results = Driver.Cli.driver {(args_for "" "") with files; eval= Some "Low.f() + Top.f()"} in
    let places = function
      | Args.Warnings warnings ->
          CCList.map (fun (w : Error.warning) -> Loc.file w.loc) warnings
      | _ ->
          []
    in
    assert_equal ~printer:print_lines ["Low.vult"; "Top.vult"] (CCList.concat_map places results)

  (* The generated code calls 'inner' only to create the table of 'outer' *)
  let test_run_checks_nested _ =
    let code =
      {|fun inner(x : real) : real @[table(min = 0.0, max = 1.0, size = 16)] { return x * x; }
fun helper(x : real) : real { return inner(x) + 1.0; }
fun outer(x : real) : real @[table(min = 0.0, max = 8.0, size = 16)] { return helper(x) + x; }
fun f() : real { return outer(20.0); }|}
    in
    let results = Driver.Cli.driver {(args_for "Nested.vult" code) with eval= Some "Nested.f()"} in
    let lines = function
      | Args.Warnings warnings ->
          CCList.map (fun (w : Error.warning) -> string_of_int (Loc.line w.loc)) warnings
      | _ ->
          []
    in
    assert_equal ~printer:print_lines ["4"] (CCList.concat_map lines results)

  (* The functions that are not inlined in the second evaluation reach the limit of nested calls *)
  let test_run_checks_depth _ =
    let code =
      {|fun half(x : real) : real { return x * 0.5; }
fun down(n : int) : real { if (n <= 0) { return sqrt(half(0.0 - 1.0)); } return down(n - 1); }|}
    in
    let evaluate n =
      match CCList.rev (Driver.Cli.driver {(args_for "Deep.vult" code) with eval= Some n}) with
      | Args.EvalResult _ :: _ ->
          true
      | _ ->
          false
    in
    let calls = CCList.init 60 (fun n -> Printf.sprintf "Deep.down(%i)" n) in
    let fast n = evaluate (Printf.sprintf "clip(%s, 0.0, 1.0)" n) in
    assert_equal ~printer:string_of_int
      (CCList.length (CCList.filter fast calls))
      (CCList.length (CCList.filter evaluate calls))

  (* The second evaluation, which finds the operation, uses the same random numbers *)
  let test_run_checks_random _ =
    Random.init 3 ;
    let input = Random.float 1.0 -. 2.0 in
    Random.init 3 ;
    let expected =
      Printf.sprintf "not-a-number 17<1: The result has NaN. The first one is here: sqrt(%g) is not a number." input
    in
    assert_equal ~printer:print_lines [expected; "nan"] (evaluate "Run.noise()")

  let test_failure_origin _ =
    let code =
      {|fun half(x : real) : real { return sqrt(x - 2.0) / x; }
fun with_nan() @[test] { return half(1.0) == 1.0; }
fun without_nan() @[test] { return half(3.0) == 1.0; }|}
    in
    let expected =
      [ "Unit.with_nan: expected true but got false. The first NaN is the result of sqrt(-1) (Unit.vult:1, called from \
         Unit.vult:2)"
      ; "Unit.without_nan: expected true but got false" ]
    in
    assert_equal ~printer:print_lines expected (CCList.map describe (run_tests code))

  (* The options can be combined: selecting a language must not hide the tests *)
  let test_with_code _ =
    let results = run_tests ~code_type:CppCode "fun one() @[test(expected = 1)] { return 1; }" in
    assert_equal ~printer:print_lines ["Unit.one: ok"] (CCList.map describe results)

  (* The declaration is followed by a companion, which has to be kept *)
  let test_not_generated _ =
    let code =
      {|fun value() { mem n; n = n + 1; return n; }
and check_value() @[test(expected = 0)] { return n; }
and reset() { n = 0; }|}
    in
    match Driver.Cli.driver {(args_for "Unit.vult" code) with code= LuaCode; output= Some "unit"} with
    | [GeneratedCode files] ->
        let text = String.concat "" (CCList.map (fun (code, _) -> Pla.print code) files) in
        assert_bool "the test was generated" (not (CCString.mem ~sub:"check_value" text)) ;
        assert_bool "the companion is missing" (CCString.mem ~sub:"Unit_reset" text)
    | _ ->
        assert_failure "Only the generated code was expected"

  let test_signatures _ =
    let code =
      {|type point { val x : real; }
enum shape { Sine, Square }
constant gain = 0.5;
fun smooth(input) { mem y; y = y + (input - y) * gain; return y; }
and reset() @[init] { y = 0.0; }
fun make(x) { return point { x = x }; }
fun same(a : 't, 'n : int) : 't { return a; }
external wave(i : int) : real "wave";|}
    in
    let expected =
      {|type Sig.point { val x : real; }
enum Sig.shape { Sine, Square }
constant Sig.gain : real
fun Sig.smooth(input : real) : real  // has memory
and Sig.reset() : unit  @[init]  // has memory
fun Sig.make(x : real) : Sig.point
fun Sig.same(a : 't, 'n : int) : 't  // generic
external Sig.wave(i : int) : real|}
    in
    match Driver.Cli.driver {(args_for "Sig.vult" code) with signatures= true} with
    | [Signatures text] ->
        assert_equal ~printer:Fun.id expected text
    | _ ->
        assert_failure "Only the signatures were expected"

  let test_json _ =
    let args = args_for "Json.vult" "fun f(x : real) : real {\n   return x + 1;\n}" in
    let report = Driver.JsonReport.report args ~success:false (Driver.Cli.driver args) in
    let range = {|{"start":{"line":2,"column":14},"end":{"line":2,"column":15}}|} in
    let expected =
      Printf.sprintf
        {|{"success":false,"diagnostics":[{"severity":"error","code":"type-mismatch","message":"This expression has type 'int' but 'real' was expected","hint":"Write '1' as '1.0'.","file":"Json.vult","range":%s,"fix":{"range":%s,"replacement":"1.0"},"notes":[{"message":"The type 'real' comes from here.","file":"Json.vult","range":{"start":{"line":1,"column":10},"end":{"line":1,"column":14}}}]}],"tests":[],"outputs":[]}|}
        range range
    in
    assert_equal ~printer:Fun.id expected (Yojson.Safe.to_string report)

  (* Renaming only the declaration of a variable would break its assignments *)
  let test_unused_fix _ =
    let args = args_for "Fix.vult" "fun f() { val a = 1; val b = 1; b = 2; iter (i, 2) { } }" in
    let fixes = function
      | Args.Warnings warnings ->
          CCList.map
            (fun (w : Error.warning) ->
              match w.problem.advice with
              | Some {fix= Some {replacement; _}; _} ->
                  replacement
              | Some {fix= None; _} | None ->
                  "none" )
            warnings
      | _ ->
          []
    in
    assert_equal ~printer:print_lines ["_a"; "none"; "_i"] (CCList.concat_map fixes (Driver.Cli.driver args))

  (* The code blocks of the guide marked as 'vult' *)
  let guide_examples () : string list =
    match Str.full_split (Str.regexp "^```\\(vult\\)?$") Driver.Guide.text with
    | parts ->
        let rec examples = function
          | Str.Delim "```vult" :: Str.Text code :: rest ->
              code :: examples rest
          | (Str.Delim _ | Str.Text _) :: rest ->
              examples rest
          | [] ->
              []
        in
        examples parts

  let test_guide_examples _ =
    let check code =
      let args = args_for "Guide.vult" code in
      let results = Driver.Cli.driver {args with check= true} in
      assert_bool ("Invalid example in the guide:" ^ code) (results = [Args.CheckOk]) ;
      let failed =
        CCList.filter Driver.Cli.hasFailed (if CCString.mem ~sub:"@[test" code then run_tests code else [])
      in
      assert_equal ~printer:print_lines [] (CCList.map describe failed)
    in
    let examples = guide_examples () in
    assert_bool "The guide has no examples" (CCList.length examples > 3) ;
    CCList.iter check examples

  let test_guide_builtins _ =
    let isMissing name = not (CCString.mem ~sub:("`" ^ name) Driver.Guide.text) in
    let missing = CCList.filter isMissing (CCList.map Core.Builtin.name Core.Builtin.all) in
    assert_equal ~printer:print_lines [] missing

  let get () =
    "tools"
    >::: [ "test_results" >:: test_results
         ; "run_checks" >:: test_run_checks
         ; "run_checks_valid" >:: test_run_checks_valid
         ; "run_checks_files" >:: test_run_checks_files
         ; "run_checks_nested" >:: test_run_checks_nested
         ; "run_checks_depth" >:: test_run_checks_depth
         ; "run_checks_random" >:: test_run_checks_random
         ; "failure_origin" >:: test_failure_origin
         ; "test_with_code" >:: test_with_code
         ; "test_not_generated" >:: test_not_generated
         ; "signatures" >:: test_signatures
         ; "json" >:: test_json
         ; "unused_fix" >:: test_unused_fix
         ; "guide_examples" >:: test_guide_examples
         ; "guide_builtins" >:: test_guide_builtins ]
end

(* Programs that a wrong pass could produce *)
module VerifyTest = struct
  open Core.Prog

  let functionWith ?(args = []) ?(return = C.void_t) (body : stmt list) : top_stmt =
    let types = CCList.map (fun (p : param) -> p.t) args in
    let def = {name= "f"; args; t= (types, return); loc= Util.Loc.default; tags= []; info= default_info} in
    {top= TopFunction (def, C.sblock body); loc= Util.Loc.default}

  let x = C.eid "x" C.int_t

  let declare = C.sdecl "x" C.int_t

  let run (expected : string list) (body : top_stmt) _ =
    let problems = CCList.map (fun (p : Core.Verify.problem) -> p.msg) (Core.Verify.check [body]) in
    assert_equal ~printer:(String.concat "\n") expected problems

  let returned = run ["The returned value has type 'int' instead of 'real'"]

  let get () =
    "verify"
    >::: [ "valid" >:: run [] (functionWith ~return:C.int_t [declare; C.sreturn (C.eadd x (C.eint 1))])
         ; "nested_declaration"
           >:: run ["The variable 'x' is already declared"] (functionWith [declare; C.sblock [declare]])
         ; "separate_blocks" >:: run [] (functionWith [C.sblock [declare]; C.sblock [declare]])
         ; "return" >:: returned (functionWith ~return:C.real_t [C.sreturn (C.eint 1)])
         ; "undeclared"
           >:: run ["The variable 'x' is not declared"] (functionWith [C.sbind (C.lid "x" C.int_t) (C.eint 1)])
         ; "out_of_scope"
           >:: run ["The variable 'x' is not declared"]
                 (functionWith [C.sblock [declare]; C.sbind (C.lid "x" C.int_t) (C.eint 1)])
         ; "declared_twice" >:: run ["The variable 'x' is already declared"] (functionWith [declare; declare])
         ; "bool_in_arithmetic"
           >:: run
                 ["The second operand of '+' has type 'bool' instead of 'int'"]
                 (functionWith [declare; C.sbind_wild (C.eadd x (C.ebool true))])
         ; "unknown_function"
           >:: run ["The function 'g' is not declared"] (functionWith [C.sbind_wild (C.ecall "g" [] C.int_t)])
         ; "arity"
           >:: run ["'f' has 1 arguments instead of 0"] (functionWith [declare; C.sbind_wild (C.ecall "f" [x] C.int_t)])
         ]
end

let suite =
  "vult"
  >::: [ ErrorTest.get errors_files
       ; WarningTest.get warnings_files
       ; SubstTest.get ()
       ; ParserTest.get parser_files
       ; PassesTest.get passes_files
       ; Templates.get template_files "pd" "float"
       ; Templates.get template_files "pd" "fixed"
       ; Templates.get template_files "browser" "js"
       ; Templates.get template_files "webaudio" "js"
       ; Templates.get template_files "worklet" "js"
       ; Templates.get vcv_template_files "vcv-prototype" "lua"
         (*    ; Templates.get template_files "max" "float"
               ; Templates.get template_files "max" "fixed"
               ; Templates.get template_files "modelica" "float"
               ; Templates.get template_files "modelica" "fixed"
               ; Templates.get template_files "teensy" "fixed" *)
       ; CliTest.get all_files Native "float"
       ; CliTest.get all_files Native "fixed"
       ; CliTest.get all_files Native "lua"
       ; CliTest.get all_files Native "js"
       ; CliTest.get all_files Native "julia"
       ; CliTest.get all_files Native "python"
       ; CliTest.get all_files Native "java"
       ; CliTest.get all_files Node "float"
       ; CliTest.get all_files Node "fixed"
       ; CliTest.get all_files Node "lua"
       ; CliTest.get all_files Node "julia"
       ; CliTest.get all_files Node "python"
       ; RandomCompileTest.get test_random_code
       ; SplitCompileTest.get split_files
       ; ShortenTest.get ()
       ; TableRegressionTest.get ()
       ; InterpretPerf.get perf_files
       ; Interpret.get interpreter
       ; Differential.get Differential.known_bugs (Differential.operators @ Differential.selfChecking interpreter)
       ; PassSemantics.get (Differential.operators @ Differential.selfChecking interpreter)
       ; EvalGenericTest.get ()
       ; RenderTest.get ()
       ; LspTest.get ()
       ; ToolsTest.get ()
       ; VerifyTest.get () ]

let () =
  let _ = run_test_tt_main suite in
  ()
