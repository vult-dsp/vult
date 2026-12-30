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

open Util.Args

let tmp_dir = Filename.get_temp_dir_name ()

let init_dir = Sys.getcwd ()

let in_proj_dir file = Filename.concat init_dir file

let call_uname () =
  let ic = Unix.open_process_in "uname" in
  let uname = input_line ic in
  let () = close_in ic in
  uname

let os : string =
  match Sys.os_type with
  | "Win32" | "Cygwin" ->
      "Windows"
  | "Unix" -> (
    match call_uname () with
    | "Linux" ->
        "Linux"
    | "Darwin" ->
        "OSX"
    | _ ->
        failwith "cannot get os"
    | exception _ ->
        failwith "cannot get os" )
  | _ ->
      failwith "cannot get os"

let isInstalled (cmd : string) : bool =
  let check =
    if os = "Windows" then Printf.sprintf "where %s > NUL 2>&1" cmd
    else Printf.sprintf "command -v %s > /dev/null 2>&1" cmd
  in
  Sys.command check = 0

let files =
  [ "test/perf/saw_eptr_perf.vult"
  ; "test/perf/saw_ptr1_perf.vult"
  ; "test/perf/saw_ptr2_perf.vult"
  ; "test/perf/saw_r_perf.vult"
  ; "test/perf/sawcore_perf.vult"
  ; "test/perf/saw_blit_perf.vult"
  ; "test/perf/blit_perf.vult"
  ; "test/perf/minblep_perf.vult"
  ; "test/perf/noise_perf.vult"
  ; "test/perf/phd_perf.vult"
  ; "test/perf/sine_perf.vult"
  ; "test/perf/tricore_perf.vult"
  ; "test/perf/svf_perf.vult"
  ; "test/perf/ladder_euler_perf.vult"
  ; "test/perf/ladder_heun_perf.vult"
  ; "test/perf/rescomb_perf.vult"
  ; "test/perf/bitcrush_perf.vult"
  ; "test/perf/saturate_soft_perf.vult"
  ; "test/perf/saturate_perf.vult"
  ; "test/perf/clipper_perf.vult"
  ; "test/perf/short_delay_perf.vult" ]
  |> CCList.map in_proj_dir

let includes = ["examples/util"; "examples/osc"; "examples/filters"; "examples/effects"] |> CCList.map in_proj_dir

let showError e =
  match e with
  | Util.Error.Errors errors ->
      let error_strings = Util.Error.reportErrors errors in
      prerr_endline error_strings
  | _ ->
      raise e

(** Time that a program takes in one language to calculate one second of audio *)
type measurement = {program: string; language: string; time: float  (** milliseconds *)}

(** Reads a line like [Sine_perf<tab>Java<tab>0,41 ms/s]. Some languages print a decimal comma. *)
let parseMeasurement (line : string) : measurement option =
  match String.split_on_char '\t' line with
  | [program; language; result] -> (
    match String.split_on_char ' ' (String.trim result) with
    | [number; "ms/s"] -> (
      match float_of_string_opt (String.map (function ',' -> '.' | c -> c) number) with
      | Some time when time > 0.0 ->
          Some {program; language; time}
      | Some _ | None ->
          None )
    | _ ->
        None )
  | _ ->
      None

let readLines (cmd : string) : string list =
  let ic = Unix.open_process_in cmd in
  let lines = CCIO.read_lines_l ic in
  ignore (Unix.close_process_in ic) ;
  lines

(** Short runs are repeated because another process or a slow start changes their time a lot *)
let repetitions (measurement : measurement) : int = if measurement.time < 10.0 then 4 else 0

(** Runs a benchmark, shows the fastest result and returns it *)
let runBenchmark (cmd : string) : measurement list =
  let measure () = CCList.filter_map parseMeasurement (readLines cmd) in
  let fastest a b = if b.time < a.time then b else a in
  let lines = readLines cmd in
  match CCList.filter_map parseMeasurement lines with
  | [] ->
      CCList.iter print_endline lines ; []
  | first :: _ ->
      let others = CCList.init (repetitions first) (fun _ -> measure ()) |> CCList.flatten in
      let best = CCList.fold_left fastest first others in
      Printf.printf "%s\t%s\t%.3f ms/s\n%!" best.program best.language best.time ;
      [best]

(** The mean for ratios: twice as fast and twice as slow cancel out *)
let geometricMean (values : float list) : float =
  let sum = CCList.fold_left (fun acc value -> acc +. log value) 0.0 values in
  exp (sum /. float_of_int (CCList.length values))

type summary =
  { name: string
  ; count: int  (** number of measured programs *)
  ; mean: float  (** milliseconds *)
  ; ratios: float list  (** times relative to the reference language, one for each program that both have *) }

let referenceLanguage = "C++ fl"

(** Summary of each language, from the fastest to the slowest *)
let summarize (measurements : measurement list) : summary list =
  let reference = CCList.filter (fun m -> m.language = referenceLanguage) measurements in
  let ratio m =
    CCList.find_opt (fun r -> r.program = m.program) reference |> CCOption.map (fun r -> m.time /. r.time)
  in
  let summary name =
    let own = CCList.filter (fun m -> m.language = name) measurements in
    { name
    ; count= CCList.length own
    ; mean= geometricMean (CCList.map (fun m -> m.time) own)
    ; ratios= CCList.filter_map ratio own }
  in
  CCList.map (fun m -> m.language) measurements
  |> CCList.sort_uniq ~cmp:String.compare |> CCList.map summary
  |> CCList.sort (fun a b -> Float.compare a.mean b.mean)

let showSummary (measurements : measurement list) : unit =
  let showRow {name; count; mean; ratios} =
    let relative =
      match ratios with
      | [] ->
          Printf.sprintf "%9s %9s %9s" "-" "-" "-"
      | first :: rest ->
          let lowest = CCList.fold_left Float.min first rest in
          let highest = CCList.fold_left Float.max first rest in
          Printf.sprintf "%8.2fx %8.2fx %8.2fx" (geometricMean ratios) lowest highest
    in
    Printf.printf "%-10s %8d %10.2f %s\n" name count mean relative
  in
  match summarize measurements with
  | [] ->
      ()
  | rows ->
      Printf.printf "\nTime for one second of audio, from the fastest to the slowest language.\n" ;
      Printf.printf "The last three columns are relative to %s (geometric mean, lowest and highest).\n\n"
        referenceLanguage ;
      Printf.printf "%-10s %8s %10s %9s %9s %9s\n" "Language" "Programs" "Mean ms/s" "Relative" "Lowest" "Highest" ;
      CCList.iter showRow rows ;
      flush stdout

(* The optimizer needs the same options when it compiles and when it links *)
let cppOptimization = "-O3 -march=native -flto -ffast-math"

let compileFile (file : string) =
  let basename = Filename.chop_extension (Filename.basename file) in
  let cmd =
    Printf.sprintf "g++ %s -std=c++11 -Werror -I. -I%s -c %s -o %s.o" cppOptimization (in_proj_dir "runtime") file
      basename
  in
  if Sys.command cmd <> 0 then failwith ("Failed to compile " ^ file)

let linkFiles (output : string) (files : string list) =
  let lflags = if os = "Linux" then "-lm" else "" in
  let cmd = Printf.sprintf "g++ %s -o %s %s %s" cppOptimization output (String.concat " " files) lflags in
  if Sys.command cmd <> 0 then failwith "Failed to link "

let generateC (filename : string) (output : string) real : unit =
  let args =
    { default_arguments with
      files= [File filename]
    ; code= CppCode
    ; output= Some output
    ; real
    ; template= Some "performance"
    ; includes }
  in
  let output = Driver.Cli.driver args in
  CCList.iter (Driver.Cli.showResult args) output

let generateJs (filename : string) (output : string) : unit =
  let args =
    { default_arguments with
      files= [File filename]
    ; code= JSCode
    ; output= Some output
    ; real= Float
    ; template= Some "performance"
    ; includes }
  in
  let output = Driver.Cli.driver args in
  CCList.iter (Driver.Cli.showResult args) output

let generateLua (filename : string) (output : string) : unit =
  let args =
    { default_arguments with
      files= [File filename]
    ; code= LuaCode
    ; output= Some output
    ; real= Float
    ; template= Some "performance"
    ; includes }
  in
  let output = Driver.Cli.driver args in
  CCList.iter (Driver.Cli.showResult args) output

let generateJulia (filename : string) (output : string) : unit =
  let args =
    { default_arguments with
      files= [File filename]
    ; code= JuliaCode
    ; output= Some output
    ; real= Float
    ; template= Some "performance"
    ; includes }
  in
  let output = Driver.Cli.driver args in
  CCList.iter (Driver.Cli.showResult args) output

let generateJava (filename : string) (output : string) : unit =
  let args =
    { default_arguments with
      files= [File filename]
    ; code= JavaCode
    ; output= Some output
    ; real= Float
    ; template= Some "performance"
    ; includes }
  in
  let output = Driver.Cli.driver args in
  CCList.iter (Driver.Cli.showResult args) output

let generatePython (filename : string) (output : string) : unit =
  let args =
    { default_arguments with
      files= [File filename]
    ; code= PythonCode
    ; output= Some output
    ; real= Float
    ; template= Some "performance"
    ; includes }
  in
  let output = Driver.Cli.driver args in
  CCList.iter (Driver.Cli.showResult args) output

let generateZig (filename : string) (output : string) : unit =
  let args =
    { default_arguments with
      files= [File filename]
    ; code= ZigCode
    ; output= Some output
    ; real= Float
    ; template= Some "performance"
    ; includes }
  in
  let output = Driver.Cli.driver args in
  CCList.iter (Driver.Cli.showResult args) output

let realString f = match f with Fixed -> "fixed" | Float -> "float"

[@@@warning "-32"]

let runC real_type vultfile =
  try
    let output = Filename.chop_extension (Filename.basename vultfile) in
    Sys.chdir tmp_dir ;
    generateC vultfile output real_type ;
    compileFile (output ^ ".cpp") ;
    compileFile (in_proj_dir "runtime/vultin.cpp") ;
    linkFiles ("perf_" ^ realString real_type) ["vultin.o"; output ^ ".o"] ;
    let measurements = runBenchmark ("./perf_" ^ realString real_type) in
    Sys.remove (output ^ ".cpp") ;
    Sys.remove (output ^ ".h") ;
    Sys.chdir init_dir ;
    measurements
  with e -> showError e ; []

let runJs vultfile =
  try
    let output = Filename.chop_extension (Filename.basename vultfile) in
    Sys.chdir tmp_dir ;
    generateJs vultfile output ;
    let measurements = runBenchmark ("node " ^ output ^ ".js") in
    Sys.chdir init_dir ; measurements
  with e -> showError e ; []

let runZig vultfile =
  try
    let output = Filename.chop_extension (Filename.basename vultfile) in
    Sys.chdir tmp_dir ;
    generateZig vultfile output ;
    (* Zig never deletes the object files it leaves in the cache, by default the global one *)
    let cache = ".zig-cache-" ^ output in
    let compile = Printf.sprintf "zig build-exe -O ReleaseFast --cache-dir %s %s.zig" cache output in
    let compiled = Sys.command compile = 0 in
    ignore (Sys.command ("rm -rf " ^ cache)) ;
    (* Compilation failures are reported as a warning and skipped instead of aborting the whole
       benchmark run. *)
    let measurements =
      if compiled then runBenchmark ("./" ^ output)
      else (
        Printf.eprintf "Warning: Zig compilation failed for %s\n%!" output ;
        [] )
    in
    Sys.chdir init_dir ; measurements
  with e -> showError e ; []

let generateJsBun (filename : string) (output : string) : unit =
  let args =
    { default_arguments with
      files= [File filename]
    ; code= JSCode
    ; output= Some output
    ; real= Float
    ; template= Some "performance-bun"
    ; includes }
  in
  let output = Driver.Cli.driver args in
  CCList.iter (Driver.Cli.showResult args) output

let runBun vultfile =
  try
    let output = Filename.chop_extension (Filename.basename vultfile) in
    Sys.chdir tmp_dir ;
    generateJsBun vultfile output ;
    let measurements = runBenchmark ("bun " ^ output ^ ".js") in
    Sys.chdir init_dir ; measurements
  with e -> showError e ; []

let runLua vultfile =
  try
    let output = Filename.chop_extension (Filename.basename vultfile) in
    Sys.chdir tmp_dir ;
    generateLua vultfile output ;
    let measurements = runBenchmark ("luajit -O3 " ^ output ^ ".lua") in
    Sys.chdir init_dir ; measurements
  with e -> showError e ; []

let runStandardLua vultfile =
  try
    let output = Filename.chop_extension (Filename.basename vultfile) in
    Sys.chdir tmp_dir ;
    generateLua vultfile output ;
    let measurements = runBenchmark ("lua " ^ output ^ ".lua") in
    Sys.chdir init_dir ; measurements
  with e -> showError e ; []

let runJulia vultfile =
  try
    let output = Filename.chop_extension (Filename.basename vultfile) in
    Sys.chdir tmp_dir ;
    generateJulia vultfile output ;
    let measurements = runBenchmark ("julia -O3 " ^ output ^ ".jl") in
    Sys.chdir init_dir ; measurements
  with e -> showError e ; []

(* The JIT is only used by the versions of Python that were compiled with it *)
let runPython vultfile =
  try
    let output = Filename.chop_extension (Filename.basename vultfile) in
    Sys.chdir tmp_dir ;
    generatePython vultfile output ;
    let measurements = runBenchmark ("PYTHON_JIT=1 python3 -O " ^ output ^ ".py") in
    Sys.chdir init_dir ; measurements
  with e -> showError e ; []

let runJava vultfile =
  try
    let output = Filename.chop_extension (Filename.basename vultfile) in
    let module_name = Pparser.Parse.moduleName vultfile in
    let class_name = String.capitalize_ascii output in
    Sys.chdir tmp_dir ;
    generateJava vultfile output ;
    (* Now we have two files: output.java and outputPerf.java *)
    let main_java_file = output ^ ".java" in
    let perf_java_file = output ^ "Perf.java" in
    let proper_main_file = class_name ^ ".java" in
    let proper_perf_file = module_name ^ "Perf.java" in
    (* Rename files to match class names *)
    Sys.rename main_java_file proper_main_file ;
    Sys.rename perf_java_file proper_perf_file ;
    (* Create package directory *)
    ignore (Sys.command "mkdir -p vult") ;
    (* Compile both Java files *)
    let compile_cmd = "javac " ^ proper_main_file ^ " " ^ proper_perf_file in
    let measurements =
      if Sys.command compile_cmd <> 0 then (
        (* If compilation fails, print a warning but don't fail the whole test *)
        Printf.eprintf "Warning: Java compilation failed for %s\n%!" module_name ;
        Printf.printf "%s\tJava\tCompilation Failed\n%!" module_name ;
        [] )
      else (
        (* Move class files to package directory *)
        ignore (Sys.command "mv *.class vult/") ;
        (* Run the performance test *)
        let run_cmd = "java -cp . vult." ^ module_name ^ "Perf" in
        runBenchmark run_cmd )
    in
    (* Clean up *)
    (try Sys.remove proper_main_file with _ -> ()) ;
    (try Sys.remove proper_perf_file with _ -> ()) ;
    ignore (Sys.command "rm -rf vult/") ;
    Sys.chdir init_dir ;
    measurements
  with e -> showError e ; []

let runInterpreter vultfile =
  try
    let module_name = Pparser.Parse.moduleName vultfile in
    let samples = Generators.T_performance.warmup + (44100 * int_of_float Generators.T_performance.time) in
    (* The interpreter has no compilation to wait for, so the warm-up samples are part of the measurement *)
    let main =
      Printf.sprintf
        "fun main() : real { val acc = 0.0; iter(i, %i) { acc = acc + %s.process(real(i %% 1024) / 1024.0); } return \
         acc; }"
        samples module_name
    in
    let args =
      {default_arguments with files= [Code ("Perf.vult", main); File vultfile]; eval= Some "Perf.main"; includes}
    in
    let parsed, _ = Driver.Loader.loadFiles args args.files in
    let env, stmts = Core.Typechecking.typecheck_and_elaborate args parsed in
    let env, stmts = Core.Toprog.convert args env stmts in
    let stmts = Core.Passes.run args stmts in
    let iprog = Driver.Cli.compileForInterpreter args stmts in
    let t1 = Sys.time () in
    let _result = Core.Interpreter.evaluateMainExpression args env iprog "Perf.main()" in
    let t2 = Sys.time () in
    let time = (t2 -. t1) *. 1000.0 *. 44100.0 /. float_of_int samples in
    Printf.printf "%s\tEval\t%.3f ms/s\n%!" module_name time ;
    [{program= module_name; language= "Eval"; time}]
  with Util.Error.Errors errors ->
    let error_strings = Util.Error.reportErrors errors in
    prerr_endline error_strings ; exit 1

let main () =
  let benchmarks =
    [ (["g++"], fun f -> runC Float f @ runC Fixed f)
    ; (["lua"], runStandardLua)
    ; (["luajit"], runLua)
    ; (["node"], runJs)
    ; (["bun"], runBun)
    ; (["julia"], runJulia)
    ; (["python3"], runPython)
    ; (["javac"; "java"], runJava)
    ; (["zig"], runZig) ]
  in
  let available =
    CCList.filter
      (fun (tools, _) ->
        let missing = CCList.filter (fun tool -> not (isInstalled tool)) tools in
        if missing <> [] then Printf.eprintf "Skipping benchmarks: %s not installed\n%!" (String.concat ", " missing) ;
        missing = [] )
      benchmarks
  in
  let measureFile f =
    let compiled = CCList.flat_map (fun (_, run) -> run f) available in
    compiled @ runInterpreter f
  in
  showSummary (CCList.flat_map measureFile files)
;;

main ()
