(* Differential tests between the interpreter and the code generators.

   Every backend generates code for the same program, a small driver written in the target
   language calls the functions of the program and prints one result per line, and the lines are
   compared with the values returned by the interpreter.

   The arguments of the calls are only present in the driver. The compiler cannot fold them, so
   the operators and builtins reach the generated code.

   Bugs that are not fixed yet are listed in [known_bugs]. A listed bug does not fail the test,
   but the test fails when the bug is gone, so that the list stays accurate. *)
open OUnit2
open Util
open Tcommon

type backend = Interpreter | CppFloat | CppFixed | Lua | Js | Java | Python | Zig

type value = Int of int | Real of float

type return = ReturnsInt | ReturnsReal

type call = {fn: string; args: value list; return: return}

type program =
  { file: string
  ; calls: call list
  ; expected: string option  (** result of every call, the interpreter provides it when missing *)
  ; skip: (backend * string) list  (** backends the program does not apply to, with the reason *) }

(** Part of a program affected by a known bug *)
type scope = Program  (** the generated code does not build or load *) | Functions of string list

type known_bug = {backends: backend list; program: string; scope: scope; bug: string}

let generators = [CppFloat; CppFixed; Lua; Js; Java; Python; Zig]

let backendName = function
  | Interpreter ->
      "interpreter"
  | CppFloat ->
      "cpp-float"
  | CppFixed ->
      "cpp-fixed"
  | Lua ->
      "lua"
  | Js ->
      "js"
  | Java ->
      "java"
  | Python ->
      "python"
  | Zig ->
      "zig"

let test_directory = Filename.concat initial_dir "test"

let quote = Filename.quote

let hasTool =
  let check cmd = lazy (tryToRun (cmd ^ " > /dev/null 2>&1")) in
  let cpp = check "c++ --version" in
  let lua = check "luajit -v" in
  let js = check "node --version" in
  let java = check "javac -version" in
  let python = check "python3 --version" in
  let zig = check "zig version" in
  fun backend ->
    Lazy.force
      ( match backend with
      | Interpreter ->
          lazy true
      | CppFloat | CppFixed ->
          cpp
      | Lua ->
          lua
      | Js ->
          js
      | Java ->
          java
      | Python ->
          python
      | Zig ->
          zig )

let showValue = function
  | Int n ->
      string_of_int n
  | Real x ->
      (* the literal needs a decimal point in every target language *)
      let s = Printf.sprintf "%.9g" x in
      if String.exists (fun c -> c = '.' || c = 'e') s then s else s ^ ".0"

let showCall (c : call) = Printf.sprintf "%s(%s)" c.fn (String.concat ", " (List.map showValue c.args))

let moduleName file = Filename.basename file |> Filename.chop_extension |> String.capitalize_ascii

(* {2 Drivers} *)

(* Functions with state take a context as first argument, created by the function returned here *)
let hasContext (source : string) (name : string) (suffix : string) = CCString.mem ~sub:(name ^ suffix) source

let lines f calls = String.concat "\n" (List.map f calls)

let cppDriver ~fixed base source modname calls =
  let arg = function
    | Int n ->
        string_of_int n
    | Real _ as v when fixed ->
        Printf.sprintf "float_to_fix(%sf)" (showValue v)
    | Real _ as v ->
        showValue v ^ "f"
  in
  let call (c : call) =
    let name = modname ^ "_" ^ c.fn in
    let args = List.map arg c.args in
    let context, args =
      if hasContext source name "_type_init(" then
        (Printf.sprintf "%s_type ctx; %s_type_init(ctx); " name name, "ctx" :: args)
      else ("", args)
    in
    let result = Printf.sprintf "%s(%s)" name (String.concat ", " args) in
    let print =
      match c.return with
      | ReturnsInt ->
          Printf.sprintf "printf(\"%%d\\n\", (int)%s);" result
      | ReturnsReal when fixed ->
          Printf.sprintf "printf(\"%%.9g\\n\", fix_to_float(%s));" result
      | ReturnsReal ->
          Printf.sprintf "printf(\"%%.9g\\n\", %s);" result
    in
    Printf.sprintf "  { %s%s }" context print
  in
  Printf.sprintf "#include <stdio.h>\n#include \"%s.h\"\nint main() {\n%s\n}\n" base (lines call calls)

(* The call expression for the languages where contexts are created by a function *)
let allocCall prefix source modname (c : call) =
  let name = modname ^ "_" ^ c.fn in
  let args = List.map showValue c.args in
  let args =
    if hasContext source name "_type_alloc" then Printf.sprintf "%s%s_type_alloc()" prefix name :: args else args
  in
  Printf.sprintf "%s%s(%s)" prefix name (String.concat ", " args)

let luaDriver base source modname calls =
  (* %d hides the fractional part of a number, %.17g does not *)
  let call c = Printf.sprintf "show(function() return %s end)" (allocCall "" source modname c) in
  Printf.sprintf
    {|dofile("%s.lua")
local function show(f)
  local ok, r = pcall(f)
  print(ok and string.format("%%.17g", r) or "error " .. tostring(r))
end
%s
|}
    base (lines call calls)

let jsDriver base source modname calls =
  let call c = Printf.sprintf "show(() => %s);" (allocCall "m." source modname c) in
  Printf.sprintf
    {|const m = require("./%s.js");
function show(f) {
  try { console.log(String(f())); } catch (e) { console.log("error " + e.message); }
}
%s
|}
    base (lines call calls)

let pythonDriver source modname calls =
  let call c = Printf.sprintf "show(lambda: %s)" (allocCall "m." source modname c) in
  Printf.sprintf
    {|import generated as m
def show(f):
    try:
        print(f())
    except Exception as e:
        print("error", e)
%s
|}
    (lines call calls)

(* The generated functions are private, the driver calls them by reflection *)
let javaDriver source modname calls =
  let arg = function Int n -> string_of_int n | Real _ as v -> showValue v ^ "f" in
  let call (c : call) =
    let name = modname ^ "_" ^ c.fn in
    let args = List.map arg c.args in
    let args =
      if hasContext source name "_type_alloc()" then Printf.sprintf "call(\"%s_type_alloc\")" name :: args else args
    in
    Printf.sprintf "    System.out.println(call(%s));" (String.concat ", " (Printf.sprintf "\"%s\"" name :: args))
  in
  Printf.sprintf
    {|import java.lang.reflect.Method;
public class Driver {
  static final vult.%s m = new vult.%s();
  static Object call(String name, Object... args) throws Exception {
    for (Method f : m.getClass().getDeclaredMethods())
      if (f.getName().equals(name)) { f.setAccessible(true); return f.invoke(m, args); }
    throw new Exception("missing " + name);
  }
  public static void main(String[] argv) throws Exception {
%s
  }
}
|}
    modname modname (lines call calls)

(* Zig functions are private to their file, the driver is appended to the generated code *)
let zigDriver source modname calls =
  let call (c : call) =
    let name = modname ^ "_" ^ c.fn in
    let args = List.map showValue c.args in
    let context, args =
      if hasContext source name "_type_init(" then
        (Printf.sprintf "var ctx: %s_type = undefined; %s_type_init(&ctx); " name name, "&ctx" :: args)
      else ("", args)
    in
    let fmt = match c.return with ReturnsInt -> "{d}" | ReturnsReal -> "{e}" in
    Printf.sprintf "   { %sstd.debug.print(\"%s\\n\", .{%s(%s)}); }" context fmt name (String.concat ", " args)
  in
  Printf.sprintf "%s\npub fn main() void {\n%s\n}\n" source (lines call calls)

(* {2 Execution} *)

let includes = List.map (Filename.concat test_directory) ["differential"; "interpreter"; "passes"]

let failOnErrors results =
  List.iter (function Args.Errors errors -> assert_failure (Error.reportErrors errors) | _ -> ()) results

let interpret (file : string) (c : call) : string =
  let args =
    Args.{default_arguments with files= [File file]; eval= Some (moduleName file ^ "." ^ showCall c); includes}
  in
  let results = Driver.Cli.driver args in
  failOnErrors results ;
  match List.find_map (function Args.EvalResult v -> Some v | _ -> None) results with
  | Some value ->
      value
  | None ->
      assert_failure ("The interpreter returned no value for " ^ showCall c)

let readAll file = CCIO.with_in file CCIO.read_all

let writeAll file text = CCIO.with_out file (fun oc -> output_string oc text)

let generate backend (file : string) (output : string) =
  let code, real =
    match backend with
    | Interpreter ->
        (Args.NoCode, Args.Float)
    | CppFloat ->
        (Args.CppCode, Args.Float)
    | CppFixed ->
        (CppCode, Fixed)
    | Lua ->
        (LuaCode, Float)
    | Js ->
        (JSCode, Float)
    | Java ->
        (JavaCode, Float)
    | Python ->
        (PythonCode, Float)
    | Zig ->
        (ZigCode, Float)
  in
  let args =
    Args.{default_arguments with files= [File file]; code; real; output= Some output; force_write= true; includes}
  in
  (* the snapshot tests shorten the literals, here they need all the digits *)
  let reduce_precision = !Vfloat.reduce_precision in
  Vfloat.reduce_precision := false ;
  let results =
    Fun.protect
      ~finally:(fun () -> Vfloat.reduce_precision := reduce_precision)
      (fun () ->
        let results = Driver.Cli.driver args in
        failOnErrors results ;
        List.map
          (function Args.GeneratedCode files -> List.map (fun (t, path) -> (Pla.print t, path)) files | _ -> [])
          results )
  in
  List.iter (List.iter (fun (text, path) -> FileIO.write path text |> ignore)) results

(* Writes the driver and returns the command that builds and runs it *)
let prepare backend dir base modname calls : string =
  let in_dir name = Filename.concat dir name in
  let write name text = writeAll (in_dir name) text in
  match backend with
  | Interpreter ->
      "true"
  | CppFloat | CppFixed ->
      let source = readAll (in_dir (base ^ ".h")) ^ readAll (in_dir (base ^ ".cpp")) in
      write "driver.cpp" (cppDriver ~fixed:(backend = CppFixed) base source modname calls) ;
      Printf.sprintf "c++ -std=c++11 -O1 -w -I%s -I. driver.cpp %s.cpp vultin.cpp -o driver && ./driver"
        (quote (Filename.concat initial_dir "runtime"))
        base
  | Lua ->
      write "driver.lua" (luaDriver base (readAll (in_dir (base ^ ".lua"))) modname calls) ;
      "luajit driver.lua"
  | Js ->
      write "driver.js" (jsDriver base (readAll (in_dir (base ^ ".js"))) modname calls) ;
      "node driver.js"
  | Python ->
      let source = readAll (in_dir (base ^ ".py")) in
      (* a module named as the program can clash with the standard library, e.g. builtins *)
      write "generated.py" source ;
      write "driver.py" (pythonDriver source modname calls) ;
      "python3 driver.py"
  | Java ->
      let source = readAll (in_dir (base ^ ".java")) in
      (* javac requires the file to be named as the class *)
      Sys.remove (in_dir (base ^ ".java")) ;
      write (modname ^ ".java") source ;
      write "Driver.java" (javaDriver source modname calls) ;
      Printf.sprintf "javac -nowarn -d . %s.java Driver.java && java -cp . Driver" modname
  | Zig ->
      write "driver.zig" (zigDriver (readAll (in_dir (base ^ ".zig"))) modname calls) ;
      (* std.debug.print writes to stderr *)
      "zig build-exe driver.zig && ./driver 2>&1"

(* Relative above 1.0 and absolute below. C++, Java and Zig compute with 32-bit floats, and the
   fixed-point functions are approximations. *)
let tolerance = function CppFixed -> 1e-2 | _ -> 1e-5

let agrees backend (return : return) expected got =
  match (float_of_string_opt expected, float_of_string_opt got) with
  | Some a, Some b -> (
    match return with
    | ReturnsInt ->
        Float.equal a (b +. 0.0)
    | ReturnsReal ->
        Float.equal a b || Float.abs (a -. b) <= tolerance backend *. Float.max 1.0 (Float.abs a) )
  | _ ->
      false

(* Runs the generated code and returns the lines it printed, or the error *)
let execute backend dir file (calls : call list) : (string list, string) result =
  let base = Filename.chop_extension (Filename.basename file) in
  if Sys.command (Printf.sprintf "rm -rf %s && mkdir -p %s" (quote dir) (quote dir)) <> 0 then
    assert_failure ("failed to create " ^ dir) ;
  generate backend file (Filename.concat dir base) ;
  let cmd = prepare backend dir base (moduleName file) calls in
  let status = Sys.command (Printf.sprintf "cd %s && (%s) > out.txt 2> err.txt" (quote dir) cmd) in
  let out = readAll (Filename.concat dir "out.txt") in
  let got = CCString.lines out in
  if status <> 0 then Error (CCString.take 1500 (readAll (Filename.concat dir "err.txt") ^ out))
  else if List.compare_lengths got calls <> 0 then
    Error (Printf.sprintf "%d results expected but got %d" (List.length calls) (List.length got))
  else Ok got

let run (known : known_bug list) backend (p : program) _context =
  skip_if (not (hasTool backend)) ("no toolchain for " ^ backendName backend) ;
  let name = backendName backend in
  let base = Filename.chop_extension (Filename.basename p.file) in
  let file = Filename.concat test_directory p.file in
  let dir = Filename.concat tmp_dir (Printf.sprintf "vult_differential_%s_%s" base name) in
  let known = List.filter (fun k -> k.program = base && List.mem backend k.backends) known in
  let whole_program = List.exists (fun k -> k.scope = Program) known in
  let known_functions = List.concat_map (fun k -> match k.scope with Program -> [] | Functions l -> l) known in
  let results =
    if backend = Interpreter then Ok (List.map (interpret file) p.calls) else execute backend dir file p.calls
  in
  match results with
  | Error _ when whole_program ->
      ()
  | Error msg ->
      assert_failure (Printf.sprintf "The generated code failed in %s\n%s" dir msg)
  | Ok _ when whole_program ->
      assert_failure (Printf.sprintf "%s builds with %s now, remove it from known_bugs" base name)
  | Ok got ->
      let expected =
        match p.expected with
        | Some value ->
            List.map (fun _ -> value) p.calls
        | None ->
            List.map (interpret file) p.calls
      in
      let mismatches =
        List.combine p.calls (List.combine expected got)
        |> List.filter (fun ((c : call), (expected, got)) -> not (agrees backend c.return expected got))
      in
      let fails fn = List.exists (fun ((c : call), _) -> c.fn = fn) mismatches in
      let fixed = List.filter (fun fn -> not (fails fn)) known_functions in
      let unknown = List.filter (fun ((c : call), _) -> not (List.mem c.fn known_functions)) mismatches in
      let show (c, (expected, got)) = Printf.sprintf "  %s: expected %s, %s %s" (showCall c) expected name got in
      if unknown <> [] then
        assert_failure
          (Printf.sprintf "%d of %d results differ in %s\n%s" (List.length unknown) (List.length got) dir
             (String.concat "\n" (List.map show unknown)) ) ;
      if fixed <> [] then
        assert_failure
          (Printf.sprintf "%s: %s give the right result with %s now, remove them from known_bugs" base
             (String.concat ", " fixed) name )

let get known (programs : program list) =
  let tests (p : program) =
    (* the interpreter is tested only when it does not provide the expected value *)
    (if Option.is_some p.expected then Interpreter :: generators else generators)
    |> List.filter (fun backend -> not (List.mem_assoc backend p.skip))
    |> List.map (fun backend ->
        Filename.basename p.file ^ "." ^ backendName backend >: test_case ~length:Long (run known backend p) )
  in
  "differential" >::: List.concat_map tests programs

(* {2 Programs} *)

let ints = [(7, 2); (-7, 2); (7, -2); (-7, -2); (0, 3); (3, 3); (1000, 7); (-1, 8); (12345, -67)]

let reals = [(0.5, 0.25); (-0.5, 0.75); (2.75, -1.5); (-2.75, 1.25); (-2.25, -0.5); (1.5, 1.5); (3.0, 2.0)]

let onInts names =
  List.concat_map (fun fn -> List.map (fun (a, b) -> {fn; args= [Int a; Int b]; return= ReturnsInt}) ints) names

let onReals return names =
  List.concat_map (fun fn -> List.map (fun (x, y) -> {fn; args= [Real x; Real y]; return}) reals) names

let program ?expected ?(skip = []) file calls = {file= "differential/" ^ file; calls; expected; skip}

let float_only = [(CppFixed, "the builtins have no fixed-point version")]

let operators =
  [ program "ops_int.vult"
      (onInts
         [ "add"
         ; "sub"
         ; "mul"
         ; "div"
         ; "mod"
         ; "neg"
         ; "div_mul"
         ; "nested_div"
         ; "half"
         ; "mod_pow2"
         ; "bit_and"
         ; "bit_or"
         ; "shift_left"
         ; "shift_right"
         ; "minimum"
         ; "maximum"
         ; "clipped"
         ; "absolute"
         ; "compare"
         ; "logic"
         ; "choose"
         ; "from_bool" ] )
  ; program "ops_int16.vult" (onInts ["small_add"; "small_mul"; "small_neg"])
  ; program "ops_int16_div.vult" (onInts ["small_div"; "small_mod"])
  ; program "ops_real.vult"
      ( onReals ReturnsReal
          [ "add"
          ; "sub"
          ; "mul"
          ; "div"
          ; "mod"
          ; "neg"
          ; "precedence"
          ; "minimum"
          ; "maximum"
          ; "clipped"
          ; "absolute"
          ; "floored"
          ; "sines"
          ; "tangent"
          ; "hyperbolic"
          ; "exponential"
          ; "root"
          ; "choose"
          ; "round_trip" ]
      @ onReals ReturnsInt ["to_int"; "int_floor"; "to_bool"] )
  ; program "ops_real_int16.vult" (onReals ReturnsInt ["to_int16"])
  ; program ~skip:float_only "ops_float.vult" (onReals ReturnsReal ["ceiling"; "inverse"; "arctan"; "logarithm"])
  ; program ~skip:float_only "ops_pow.vult" (onReals ReturnsReal ["power"])
  ; program "state.vult" (onInts ["counters"; "arrays"; "swap"])
  ; program "records.vult" (onInts ["records"])
  ; program "waves.vult"
      ( {fn= "samples"; args= []; return= ReturnsInt}
        :: List.concat_map
             (fun i -> List.map (fun channel -> {fn= "sample"; args= [Int channel; Int i]; return= ReturnsReal}) [0; 1])
             [0; 3; 599; 603]
      @ List.map
          (fun x -> {fn= "interpolated"; args= [Real x]; return= ReturnsReal})
          [-0.5; 0.0; 0.123; 0.5; 0.987; 1.0; 1.5] )
  ; program "early_return.vult" (onInts ["early"])
  ; program ~expected:"0" "identities.vult"
      (List.concat_map
         (fun fn ->
           List.map (fun a -> {fn; args= [Int a; Int 2]; return= ReturnsInt}) [0; 1; 7; 16; 1001; -1; -7; -16; -1001] )
         ["div_2"; "div_8"; "div_3"; "mod_2"; "mod_8"; "mul_8"; "mul_7"; "div_mod"; "div_neg"] ) ]

(* The interpreter tests: they check themselves and return a code from main() *)
let selfChecking (files : (string * int) list) =
  List.map
    (fun (file, _) ->
      { file= "interpreter/" ^ file
      ; calls= [{fn= "main"; args= []; return= ReturnsInt}]
      ; expected= None
      ; skip= [(CppFixed, "the programs compare reals with tolerances below the fixed-point resolution")] } )
    files

(* {2 Known bugs} *)

let known_bugs : known_bug list =
  let bug bug affected = List.map (fun (backends, program, scope) -> {backends; program; scope; bug}) affected in
  let main = Functions ["main"] in
  List.concat
    [ bug "fix_to_int rounds down instead of towards zero"
        [ ([CppFixed], "ops_real", Functions ["round_trip"; "to_int"])
        ; ([CppFixed], "ops_real_int16", Functions ["to_int16"]) ]
    ; bug "an int16 overflow saturates in the interpreter but not in the generated code"
        [([CppFloat; CppFixed; Java; Lua], "ops_int16", Functions ["small_mul"]); ([Zig], "ops_int16", Program)]
    ; bug "int16 is not implemented"
        [ ([Js; Python], "ops_int16", Functions ["small_add"; "small_mul"; "small_neg"])
        ; ([Js; Python], "ops_int16_div", Functions ["small_div"; "small_mod"])
        ; ([Js; Python], "ops_real_int16", Functions ["to_int16"])
        ; ([Js; Python], "int16_test", main) ]
    ; bug "int16 constants need a cast" [([Java], "int16_test", Program)]
    ; bug "int16 operands need @divTrunc and @rem" [([Zig], "ops_int16_div", Program)]
    ; bug "fix16 is not implemented"
        [([Js; Lua; Python], "strength_reduction", main); ([Zig], "strength_reduction", Program)]
    ; bug "bool() is not implemented"
        [([Js], "ops_int", Functions ["from_bool"]); ([Js], "ops_real", Functions ["to_bool"])]
    ; bug "math builtins are not defined"
        [ ([Js], "ops_real", Functions ["hyperbolic"])
        ; ([Js], "ops_float", Functions ["logarithm"])
        ; ([Lua], "ops_pow", Functions ["power"])
        ; ([Zig], "ops_pow", Program) ]
    ; bug "the math module is not imported" [([Python], "ops_pow", Functions ["power"])]
    ; bug "length() is not implemented" [([Js; Lua; Python], "builtins", main); ([Js; Lua; Python], "vm_strings", main)]
    ; bug "string operations do not compile" [([CppFloat; Java; Zig], "vm_strings", Program)]
    ; bug "constants that call functions are emitted before the functions"
        [([CppFloat; Java; Lua; Js; Python], "function_calls_in_constants", Program)]
    ; bug "an array of records is filled without creating the array" [([Js; Lua; Python], "vm_lvalues", main)]
    ; bug "record allocators are called without this" [([Js], "parallel_assign", main)]
    ; bug "irandom() can be negative" [([Java], "irandom_range", main)]
    ; bug "no initializeArray for arrays of reals" [([Java], "nested_arrays", Program)]
    ; bug "unreachable statements are rejected"
        [ ([Java], "early_return", Program)
        ; ([Java; Lua; Zig], "specialization_const_params", Program)
        ; ([Java; Lua; Zig], "specialization_nonspec_types", Program) ]
    ; bug "a function that matches every case has no final return" [([Java; Zig], "qualified_enum_patterns", Program)]
    ; bug "records and arrays that are passed to functions are declared const"
        (List.map
           (fun program -> ([Zig], program, Program))
           [ "records"
           ; "record_inference"
           ; "record_literals"
           ; "parallel_assign"
           ; "spec_name_collision"
           ; "specialization_lhs_index" ] )
    ; bug "variable names shadow runtime functions and primitive types"
        (List.map
           (fun program -> ([Zig], program, Program))
           ["edge_cases"; "generics_comprehensive"; "generics_stress"] ) ]
