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
  let args = Args.{test_arguments with files= [File file]; eval= Some (moduleName file ^ "." ^ showCall c); includes} in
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
    Args.{test_arguments with files= [File file]; code; real; output= Some output; force_write= true; includes}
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
      Printf.sprintf "c++ -std=c++11 -O1 -fwrapv -w -I%s -I. driver.cpp %s.cpp vultin.cpp -o driver && ./driver"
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
      (* std.debug.print writes to stderr. Zig never deletes the object files it leaves in the cache, by
         default the global one, so they are placed here and removed. *)
      "zig build-exe --cache-dir .zig-cache driver.zig && rm -rf .zig-cache && ./driver 2>&1"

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
  ; program "array_sizes.vult"
      (onInts ["companion_first"; "two_sizes"; "only_companions"; "nested_sizes"; "returned_tuple"])
  ; program "if_lists.vult"
      (onInts ["argument"; "chained"; "operand"; "element"; "tuple_element"; "tuple_branches"; "tuple_argument"])
    (* The functions return 1 when their result is correct. The interpreter runs the same passes as the
     generators, so comparing with it does not find the errors of the passes. *)
  ; program ~expected:"1" "assigned_arguments.vult"
      (onInts
         [ "array_variable"
         ; "record_variable"
         ; "nested_record"
         ; "nested_array"
         ; "swapped"
         ; "rotated"
         ; "chosen"
         ; "from_tuple"
         ; "array_of_records"
         ; "kept_value" ] )
  ; program ~expected:"1" "aliased_arguments.vult"
      (onInts
         ["same_record"; "same_array"; "part_of_record"; "record_with_part"; "element_of_array"; "changed_by_call"] )
  ; program ~expected:"1" "large_exponents.vult" (onInts ["small_exp"; "large_tanh"; "large_cosh"; "large_sinh"])
  ; program ~expected:"1" "list_arguments.vult"
      ~skip:[(Zig, "lists are not supported")]
      (onInts
         [ "appended"
         ; "in_memory"
         ; "assigned"
         ; "assigned_to_itself"
         ; "same_list"
         ; "list_of_records"
         ; "returned"
         ; "chosen" ] )
  ; program ~expected:"1" "iter_counters.vult" (onInts ["nested"; "outer_after_inner"; "outer_variable"])
  ; program ~expected:"1" "array_elements.vult" (onInts ["records"; "arrays_of_records"; "many_records"])
  ; program ~expected:"1" "array_of_lists.vult" ~skip:[(Zig, "lists are not supported")] (onInts ["lists"])
  ; program ~expected:"1" "assigned_parts.vult" (onInts ["member"; "element"; "whole"])
  ; program ~expected:"1" "large_factors.vult" ~skip:[(CppFixed, "the numbers do not fit")] (onInts ["large_factors"])
  ; program ~expected:"1" "zero_factors.vult" (onInts ["positive"; "negative"; "counted"])
  ; program ~expected:"1" "operation_order.vult"
      (onInts
         [ "saturated_sum"
         ; "saturated_product"
         ; "saturated_negation"
         ; "saturated_factor"
         ; "divisions"
         ; "modulos"
         ; "shifts"
         ; "real_divisions" ] )
  ; program ~expected:"1" "evaluation_order.vult"
      (onInts
         [ "selected_record"
         ; "operands"
         ; "read_before_call"
         ; "array_argument"
         ; "tuple_argument"
         ; "guarded_index"
         ; "skipped_call"
         ; "loop_condition"
         ; "loop_condition_array"
         ; "loop_condition_call"
         ; "compared_calls"
         ; "matched_tuples"
         ; "read_after_call"
         ; "read_then_call"
         ; "read_in_arguments"
         ; "read_in_condition"
         ; "same_instance"
         ; "read_after_constant_if"
         ; "constant_if_before_if"
         ; "same_argument"
         ; "part_of_argument"
         ; "same_array"
         ; "unused_argument"
         ; "conditional_argument"
         ; "argument_changes_member"
         ; "body_changes_argument"
         ; "local_with_effects" ] )
  ; program "instance_arrays.vult" (onInts ["separate"; "in_loop"])
  ; program ~expected:"1" "call_results.vult"
      (onInts
         [ "changed_result"
         ; "changed_part"
         ; "part_of_result"
         ; "changed_order"
         ; "changed_condition"
         ; "changed_loop"
         ; "if_in_tuple"
         ; "call_or_tuple"
         ; "reserved_names"
         ; "nested_companions" ] )
  ; program "records.vult" (onInts ["records"])
  ; program "copies.vult"
      (onInts
         [ "record_copy"
         ; "array_copy"
         ; "record_assign"
         ; "array_assign"
         ; "member_record"
         ; "returned"
         ; "array_of_records"
         ; "literal"
         ; "exchange"
         ; "returned_array" ] )
  ; program "overflow.vult"
      (onInts
         [ "product"
         ; "product_of_big"
         ; "masked"
         ; "shifted"
         ; "shifted_by"
         ; "largest"
         ; "smallest"
         ; "absolute"
         ; "folded"
         ; "random"
         ; "counter" ] )
  ; program "lists.vult" ~skip:[(Zig, "lists are not supported")] (onInts ["equal"; "index"; "records"])
  ; program "statements.vult"
      (onInts
         [ "bits"
         ; "bool_to_int"
         ; "clip_once"
         ; "nested"
         ; "empty_blocks"
         ; "switch_locals"
         ; "small_builtins"
         ; "literals"
         ; "negated"
         ; "short_circuit"
         ; "default_values"
         ; "int_table" ] )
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
  let fixed = (CppFixed, "the programs compare reals with tolerances below the fixed-point resolution") in
  let skip file =
    match file with
    | "list_records.vult" ->
        [fixed; (Zig, "lists are not supported")]
    | "vm_strings.vult" ->
        [fixed; (Zig, "strings cannot be concatenated")]
    | _ ->
        [fixed]
  in
  List.map
    (fun (file, _) ->
      {file= "interpreter/" ^ file; calls= [{fn= "main"; args= []; return= ReturnsInt}]; expected= None; skip= skip file} )
    files

(* {2 Known bugs} *)

let known_bugs : known_bug list = []
