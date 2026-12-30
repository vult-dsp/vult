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

type input = File of string | Code of string * string

(* The result of a function tagged with @[test]. A test that passes has no failure. *)
type test_result = {test: string; loc: Loc.t; failure: string option}

type output =
  | Version of string
  | Message of string
  | Dependencies of string list
  | ParsedCode of string
  | EvalResult of string
  | Typed of string
  | GeneratedCode of (Pla.t * string) list
  | Prog of string
  | Interpret of string
  | CheckOk
  | AudioRendered of string
  | TestResults of test_result list
  | Signatures of string
  | Errors of Error.t list
  | Warnings of Error.warning list

type code = NoCode | CppCode | JSCode | LuaCode | JavaCode | JuliaCode | PythonCode | ZigCode

type real_format = Float | Fixed

(* The way the results are printed *)
type report_format = Text | Json

(** Stores the options passed to the command line *)
type args =
  { mutable files: input list
  ; mutable dparse: bool
  ; mutable dtyped: bool
  ; mutable dlocs: bool
  ; mutable dprog: bool
  ; mutable dtoprog: bool (* Dumps the program right after the conversion to Prog, before the passes *)
  ; mutable stop_after: string option (* Stops the optimization passes after the given stage *)
  ; mutable skip_passes: string list (* The optional passes that are not run *)
  ; mutable verify: bool (* Checks that the program is well formed after every stage *)
  ; mutable dranges: bool (* Reports the checks that are not necessary *)
  ; mutable dtables: bool (* Dumps the program after the generation of the tables *)
  ; mutable dcode: bool
  ; mutable eval: string option
  ; mutable check: bool
  ; mutable run_tests: bool
  ; mutable signatures: bool
  ; mutable show_guide: bool
  ; mutable format: report_format
  ; mutable code: code
  ; mutable output: string option
  ; mutable real: real_format
  ; mutable template: string option
  ; mutable header: string option
  ; mutable header_file: string option
  ; mutable show_version: bool
  ; mutable includes: string list
  ; mutable deps: bool
  ; mutable fs: float option
  ; mutable tables: bool
  ; mutable roots: string list
  ; mutable shorten: bool
  ; mutable force_write: bool
  ; mutable output_prefix: string option
  ; mutable debug: bool
  ; mutable profile: bool
  ; mutable split: bool
  ; mutable test_mode: bool
  ; mutable dump_sexpr: bool
  ; mutable render: string option
  ; mutable java_bin_tables: bool
  ; mutable java_prefix: string option
  ; mutable extensions: string list
  ; mutable lsp: bool }

let default_arguments : args =
  { files= []
  ; dparse= false
  ; dtyped= false
  ; dlocs= false
  ; dprog= false
  ; dtoprog= false
  ; stop_after= None
  ; skip_passes= []
  ; verify= false
  ; dranges= false
  ; dtables= false
  ; dcode= false
  ; code= NoCode
  ; eval= None
  ; check= false
  ; run_tests= false
  ; signatures= false
  ; show_guide= false
  ; format= Text
  ; output= None
  ; real= Float
  ; template= None
  ; header= None
  ; header_file= None
  ; show_version= false
  ; includes= []
  ; deps= false
  ; fs= None
  ; tables= true
  ; roots= []
  ; shorten= false
  ; force_write= false
  ; output_prefix= None
  ; debug= false
  ; profile= false
  ; split= false
  ; test_mode= false
  ; dump_sexpr= false
  ; render= None
  ; java_bin_tables= false
  ; java_prefix= None
  ; extensions= []
  ; lsp= false }

type flags = {flag: string; action: Arg.spec; comment: string}

let flags result =
  [ { flag= "-code"
    ; action=
        Arg.String
          (fun s ->
            result.code <-
              ( match s with
              | "cpp" ->
                  CppCode
              | "lua" ->
                  LuaCode
              | "java" ->
                  JavaCode
              | "js" ->
                  JSCode
              | "julia" ->
                  JuliaCode
              | "python" ->
                  PythonCode
              | "zig" ->
                  ZigCode
              | _ ->
                  print_endline
                    ("Unknown language '" ^ s ^ "'. The valid options are: cpp, lua, java, js, julia, python, zig") ;
                  exit (-1) ) )
    ; comment= "language Generate code for the specified language (cpp, lua, java, js, julia, python, zig)" }
  ; { flag= "-check"
    ; action= Arg.Unit (fun () -> result.check <- true)
    ; comment= " Checks the code without generating any code (default: off)" }
  ; { flag= "-run-tests"
    ; action= Arg.Unit (fun () -> result.run_tests <- true)
    ; comment= " Runs the functions tagged with @[test] in the given files (default: off)" }
  ; { flag= "-sig"
    ; action= Arg.Unit (fun () -> result.signatures <- true)
    ; comment= " Prints the declarations of the given files with their types (default: off)" }
  ; { flag= "-guide"
    ; action= Arg.Unit (fun () -> result.show_guide <- true)
    ; comment= " Prints a short guide of the language" }
  ; { flag= "-format"
    ; action= Arg.Symbol (["text"; "json"], fun name -> result.format <- (if name = "json" then Json else Text))
    ; comment= " Sets the format of the errors and the results (default: text)" }
  ; { flag= "-o"
    ; action= Arg.String (fun output -> result.output <- Some output)
    ; comment= "output Defines the prefix of the output files" }
  ; { flag= "-force-write"
    ; action= Arg.Unit (fun () -> result.force_write <- true)
    ; comment= " Writes the generated files even if they are the same (default: off)" }
  ; { flag= "-real"
    ; action=
        Arg.String
          (fun real ->
            result.real <-
              ( match real with
              | "float" ->
                  Float
              | "fixed" ->
                  Fixed
              | _ ->
                  print_endline ("Unknown numeric format '" ^ real ^ "'. The valid options are: float, fixed") ;
                  exit (-1) ) )
    ; comment= "type Defines the numeric type for the generated code: float, fixed" }
  ; { flag= "-samplerate"
    ; action= Arg.Float (fun fs -> result.fs <- Some fs)
    ; comment= "number When set, the function samplerate() is evaluated" }
  ; { flag= "-template"
    ; action= Arg.String (fun template -> result.template <- Some template)
    ; comment= "name Defines the template used to generate code (ccode only): pd, teensy" }
  ; { flag= "-header"
    ; action= Arg.String (fun header -> result.header <- Some header)
    ; comment= "name Adds the given text to the top of the generated files." }
  ; { flag= "-header-file"
    ; action= Arg.String (fun header_file -> result.header_file <- Some header_file)
    ; comment= "name Adds text in the given file as header to the generated files." }
  ; {flag= "-eval"; action= Arg.String (fun s -> result.eval <- Some s); comment= " Runs the code (default: off)"}
  ; { flag= "-render"
    ; action= Arg.String (fun s -> result.render <- Some s)
    ; comment= " Renders audio from expression to WAV file" }
  ; { flag= "-tables"
    ; action= Arg.Bool (fun b -> result.tables <- b)
    ; comment= "bool Creates the lookup tables of the functions tagged @[table] (default: true)" }
  ; { flag= "-shorten"
    ; action= Arg.Unit (fun () -> result.shorten <- true)
    ; comment= " Creates short function names (default: off)" }
  ; { flag= "-output-prefix"
    ; action= Arg.String (fun prefix -> result.output_prefix <- Some prefix)
    ; comment= "name Prefixes the functions with the given text." }
  ; { flag= "-i"
    ; action= Arg.String (fun path -> result.includes <- path :: result.includes)
    ; comment= "path Adds the given path to the list of places to look for modules" }
  ; { flag= "-root"
    ; action= Arg.String (fun id -> result.roots <- id :: result.roots)
    ; comment= "id Performs code cleanup keeping as roots the specified functions" }
  ; { flag= "-test"
    ; action=
        Arg.Unit
          (fun () ->
            Vfloat.reduce_precision := true ;
            result.test_mode <- true )
    ; comment= " Enters a special mode useful only for testing (default: off)" }
  ; { flag= "-split-files"
    ; action= Arg.Unit (fun () -> result.split <- true)
    ; comment= " Generates individual C++ files (default: off)" }
  ; { flag= "-dump-parsed"
    ; action= Arg.Unit (fun () -> result.dparse <- true)
    ; comment= " Dumps the parse tree (default: off)" }
  ; { flag= "-dump-prog"
    ; action= Arg.Unit (fun () -> result.dprog <- true)
    ; comment= " Dumps the processed program (default: off)" }
  ; { flag= "-dump-toprog"
    ; action= Arg.Unit (fun () -> result.dtoprog <- true)
    ; comment= " Dumps the program converted to Prog, before the optimization passes (default: off)" }
  ; { flag= "-stop-after"
    ; action= Arg.String (fun s -> result.stop_after <- Some s)
    ; comment= "stage Stops the optimization passes after a stage: apply1, floor, local, apply2, sort, dce" }
  ; { flag= "-skip-pass"
    ; action= Arg.String (fun s -> result.skip_passes <- s :: result.skip_passes)
    ; comment=
        "name Skips an optimization, to find bugs in it: canonize, constants, strength, simplify, builtins, circular, \
         floor, local, dce" }
  ; { flag= "-verify"
    ; action= Arg.Unit (fun () -> result.verify <- true)
    ; comment= " Checks the program after every stage of the compiler, to find bugs in it (default: off)" }
  ; { flag= "-dump-ranges"
    ; action= Arg.Unit (fun () -> result.dranges <- true)
    ; comment=
        " Reports the clips, min, max, indices and divisors that are always valid. Use it with -root (default: off)" }
  ; { flag= "-dump-tables"
    ; action= Arg.Unit (fun () -> result.dtables <- true)
    ; comment= " Dumps the program after the generation of the tables (default: off)" }
  ; { flag= "-dump-code"
    ; action= Arg.Unit (fun () -> result.dcode <- true)
    ; comment= " Dumps the processed program just before generating code (default: off)" }
  ; { flag= "-dump-typed"
    ; action= Arg.Unit (fun () -> result.dtyped <- true)
    ; comment= " Dumps the typed program (default: off)" }
  ; { flag= "-dump-locs"
    ; action= Arg.Unit (fun () -> result.dlocs <- true)
    ; comment= " Include locations in dumped output (default: off)" }
  ; {flag= "-deps"; action= Arg.Unit (fun () -> result.deps <- true); comment= " Prints all file dependencies"}
  ; {flag= "-version"; action= Arg.Unit (fun () -> result.show_version <- true); comment= " Show the version of vult"}
  ; {flag= "-debug"; action= Arg.Unit (fun () -> result.debug <- true); comment= ""}
  ; {flag= "-profile"; action= Arg.Unit (fun () -> result.profile <- true); comment= ""}
  ; { flag= "-dump-sexpr"
    ; action= Arg.Unit (fun () -> result.dump_sexpr <- true)
    ; comment= " Dump the parsed syntax tree as S-expressions for debugging (default: off)" }
  ; { flag= "-java-bin-tables"
    ; action= Arg.Unit (fun () -> result.java_bin_tables <- true)
    ; comment= " Write large array constants as binary .table files for Java (default: off)" }
  ; { flag= "-java-prefix"
    ; action= Arg.String (fun prefix -> result.java_prefix <- Some prefix)
    ; comment= "prefix Sets the Java package prefix and adds an external import (e.g., vult.com)" }
  ; { flag= "-extension"
    ; action= Arg.String (fun ext -> result.extensions <- ext :: result.extensions)
    ; comment= "name Enables the specified language extension (e.g., vcv-prototype)" }
  ; { flag= "-lsp"
    ; action= Arg.Unit (fun () -> result.lsp <- true)
    ; comment= " Starts the language server (default: off)" } ]

(** Returns a 'arguments' type containing the options passed in the command line *)
let processArguments () : args =
  let result = {default_arguments with files= []} in
  let opts = CCList.map (fun f -> (f.flag, f.action, f.comment)) (flags result) |> Arg.align in
  let _ =
    Arg.parse opts (fun a -> result.files <- File a :: result.files) "Usage: vult file.vult [options]\noptions:"
  in
  let () = result.files <- CCList.rev result.files in
  result
