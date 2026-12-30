(* Checks that the optimizations do not change the results of the programs.

   The interpreter runs the same passes as the code generators, so an error in a pass gives the same wrong
   result in both of them, and the tests of [Differential] do not find it. Here the interpreter evaluates
   every program twice: with all the passes, and with only the ones that are needed to run it.

   When the results differ, each optional pass is run alone and removed alone to find the guilty one, and
   the program is reduced to the lines that are needed to show the problem. *)
open OUnit2
open Util
open Tcommon

let programs = OUnit2.Conf.make_int "pass_programs" 50 "Number of random programs in each test of the passes"

let seed = OUnit2.Conf.make_int "pass_seed" 1 "Seed of the random programs used to test the passes"

let batches = 8

type subject = {name: string; code: string; includes: string list}

type outcome = (string list, string) result

(* {1 Evaluation} *)

let splitValues (value : string) : string list =
  match CCString.chop_prefix ~pre:"[" value with
  | None ->
      [value]
  | Some rest ->
      CCString.split_on_char ';' (String.sub rest 0 (String.length rest - 1)) |> List.map String.trim

(* The calls are evaluated together, since most of the time is spent compiling the program *)
let together (calls : string list) : string =
  match calls with [call] -> call | _ -> "(" ^ String.concat ", " calls ^ ")"

let evaluate (subject : subject) (calls : string list) (skip_passes : string list) : outcome =
  let args =
    { test_arguments with
      Args.files= [Code (subject.name, subject.code)]
    ; eval= Some (together calls)
    ; includes= subject.includes
    ; skip_passes }
  in
  let result = function
    | Args.EvalResult value ->
        Some (Ok (splitValues value))
    | Errors errors ->
        Some (Error (Error.reportErrors errors))
    | _ ->
        None
  in
  match List.find_map result (Driver.Cli.driver args) with
  | Some outcome ->
      outcome
  | None ->
      Error "The program gave no result"
  | exception ((Failure _ | Not_found | Invalid_argument _ | Stack_overflow) as e) ->
      Error ("The compiler failed: " ^ Printexc.to_string e)

(* The program with all the numbers limited to the ranges that the compiler finds for them *)
let limited (subject : subject) (functions : string list) (calls : string list) : outcome =
  let args =
    { test_arguments with
      Args.files= [Code (subject.name, subject.code)]
    ; includes= subject.includes
    ; roots= functions
    ; skip_passes= ["dce"] }
  in
  let run () =
    let parsed, _ = Driver.Loader.loadFiles args args.files in
    let env, stmts = Core.Typechecking.typecheck_and_elaborate args parsed in
    let env, prog = Core.Toprog.convert args env stmts in
    let prog = Core.Value_ranges.limit (Core.Passes.run args prog) in
    let iprog = Driver.Cli.compileForInterpreter args prog in
    splitValues
      (Core.Interpreter.printDvalue
         (Core.Interpreter.evaluateMainExpression {args with roots= []} env iprog (together calls)) )
  in
  match run () with
  | values ->
      Ok values
  | exception Error.Errors errors ->
      Error (Error.reportErrors errors)
  | exception Core.Interpreter.Runtime_error msg ->
      Error msg

let optimized subject calls = evaluate subject calls []

let reference subject calls = evaluate subject calls Core.Passes.optional

(* The passes change the order of the operations between reals, and with it the last digits *)
let tolerance = 1e-6

let sameValue (a : string) (b : string) : bool =
  match (int_of_string_opt a, int_of_string_opt b, float_of_string_opt a, float_of_string_opt b) with
  | Some a, Some b, _, _ ->
      a = b
  | _, _, Some a, Some b ->
      Float.equal a b || Float.abs (a -. b) <= tolerance *. Float.max 1.0 (Float.abs a)
  | _ ->
      String.equal a b

let same (a : outcome) (b : outcome) : bool =
  match (a, b) with
  | Ok a, Ok b ->
      List.compare_lengths a b = 0 && List.for_all2 sameValue a b
  | Error _, Error _ ->
      true
  | Ok _, Error _ | Error _, Ok _ ->
      false

(* {1 Diagnosis} *)

(* A problem only counts when the program is valid, which the reference tells *)
let isWrong subject call =
  match reference subject [call] with
  | Error _ ->
      false
  | Ok _ as expected ->
      not (same expected (optimized subject [call]))

(* The lines of each function or type *)
let topLevel (lines : string list) : string list list =
  let isStart line = CCString.prefix ~pre:"fun " line || CCString.prefix ~pre:"type " line in
  let add line groups =
    match groups with
    | group :: rest when not (isStart (List.hd group)) ->
        (line :: group) :: rest
    | _ ->
        [line] :: groups
  in
  List.fold_right add lines []

(* Removes parts of the program while the problem remains: first functions and then groups of lines *)
let reduce (subject : subject) (call : string) : subject =
  let withLines lines = {subject with code= String.concat "\n" lines ^ "\n"} in
  let rec remove size kept parts =
    match parts with
    | [] ->
        kept
    | part :: rest ->
        let without = CCList.drop size parts in
        if isWrong (withLines (List.concat (kept @ without))) call then remove size kept without
        else remove size (kept @ [part]) rest
  in
  let rec untilFixed sizes parts =
    let reduced = List.fold_left (fun parts size -> remove size [] parts) parts sizes in
    if List.compare_lengths reduced parts < 0 then untilFixed sizes reduced else reduced
  in
  let functions = untilFixed [1] (topLevel (CCString.lines subject.code)) in
  let lines = untilFixed [8; 4; 2; 1] (List.map (fun line -> [line]) (List.concat functions)) in
  withLines (List.concat lines)

let guilty (subject : subject) (call : string) : string =
  let expected = reference subject [call] in
  let isRight skipped = same expected (evaluate subject [call] skipped) in
  let others pass = List.filter (fun other -> not (String.equal pass other)) Core.Passes.optional in
  let alone = List.filter (fun pass -> not (isRight (others pass))) Core.Passes.optional in
  let needed = List.filter (fun pass -> isRight [pass]) Core.Passes.optional in
  let show = function [] -> "none" | passes -> String.concat ", " passes in
  Printf.sprintf "wrong with only this pass: %s\nright without this pass: %s" (show alone) (show needed)

let showOutcome = function Ok values -> String.concat "; " values | Error msg -> msg

let report (subject : subject) (call : string) : string =
  Printf.sprintf "The passes change the result of %s in %s\nwithout them: %s\nwith them: %s\n%s\n\n%s" call subject.name
    (showOutcome (reference subject [call]))
    (showOutcome (optimized subject [call]))
    (guilty subject call) subject.code

(* {1 Tests} *)

type verdict = Correct | Invalid of string | Changed of string

let check ~(reduces : bool) (subject : subject) (calls : string list) : verdict =
  match reference subject calls with
  | Error msg ->
      Invalid (Printf.sprintf "%s cannot be evaluated without the optional passes\n%s" subject.name msg)
  | Ok _ as expected when same expected (optimized subject calls) ->
      Correct
  | Ok _ -> (
    match List.find_opt (isWrong subject) calls with
    | Some call ->
        Changed (report (if reduces then reduce subject call else subject) call)
    | None ->
        Changed (Printf.sprintf "The passes change the results of %s, but only when it is called together" subject.name)
    )

let expectCorrect (verdict : verdict) : unit =
  match verdict with Correct -> () | Invalid msg | Changed msg -> assert_failure msg

let randomSubject (seed : int) : subject * string list =
  let program = RandEval.generate seed in
  let call arguments fn = List.map (fun (a, b) -> Printf.sprintf "Random.%s(%s, %s)" fn a b) arguments in
  let exact = List.concat_map (call [("7", "2"); ("-7", "3"); ("0", "-5"); ("123", "45")]) program.exact in
  let approximate = List.concat_map (call [("0.3", "-1.2"); ("-2.0", "0.0"); ("1.0", "4.7")]) program.approximate in
  ({name= "random.vult"; code= program.code; includes= []}, exact @ approximate)

let randomBatch (batch : int) context =
  let count = programs context in
  let first = (seed context * 1_000_000) + (batch * count) in
  let checkSeed seed =
    let subject, calls = randomSubject seed in
    match check ~reduces:true subject calls with
    | Correct ->
        ()
    | Invalid msg | Changed msg ->
        assert_failure (Printf.sprintf "Random program %d\n%s" seed msg)
  in
  List.iter checkSeed (List.init count (fun i -> first + i))

let subjectOfFile (p : Differential.program) : subject * string list =
  let file = Filename.concat Differential.test_directory p.file in
  let subject = {name= file; code= Differential.readAll file; includes= Differential.includes} in
  (subject, List.map (fun c -> Differential.moduleName file ^ "." ^ Differential.showCall c) p.calls)

let checkFile (p : Differential.program) _ =
  let subject, calls = subjectOfFile p in
  expectCorrect (check ~reduces:false subject calls)

(* {1 Ranges} *)

(* The ranges have all the values of the program when limiting the values to them changes nothing *)
let checkRanges (subject : subject) (calls : string list) : unit =
  let functionOf call = String.trim (List.hd (CCString.split_on_char '(' call)) in
  let expected = optimized subject calls in
  let got = limited subject (List.sort_uniq String.compare (List.map functionOf calls)) calls in
  if not (same expected got) then
    assert_failure
      (Printf.sprintf "The ranges of %s do not have all the values\nexpected: %s\nlimited: %s\n\n%s" subject.name
         (showOutcome expected) (showOutcome got) subject.code )

let randomRanges (batch : int) context =
  let count = programs context in
  let first = (seed context * 1_000_000) + 500_000 + (batch * count) in
  let checkSeed seed =
    let subject, calls = randomSubject seed in
    checkRanges subject calls
  in
  List.iter checkSeed (List.init count (fun i -> first + i))

let fileRanges (p : Differential.program) _ =
  let subject, calls = subjectOfFile p in
  checkRanges subject calls

(* The random programs run in the interpreter, which does not have the reals of 32 bits, the numbers that are not valid,
   nor the functions of the host. Each of these checks was once reported as valid by mistake, except the last ones. *)
type range_case = {check: string; verdict: string; fixed: bool; code: string}

let range_cases =
  let case ?(verdict = "no") ?(fixed = false) check code = {check; verdict; fixed; code} in
  let record = "type rec { val x : real; val n : int; }\n" in
  let change = record ^ "fun change(r : rec) : bool { r.x = 100.0; r.n = 100; return true; }\n" in
  [ case "a[r.n]"
      ( change
      ^ "fun test(r : rec, c : bool) : int { val a : array(int, 4); r.n = 1; if (c || change(r)) { return a[r.n]; } \
         return 0; }" )
  ; case "a[r.n]"
      ( change
      ^ "fun test(r : rec) : int { val a : array(int, 4); r.n = 1; if (r.n < 4 && change(r)) { return a[r.n]; } return \
         0; }" )
  ; case "clip((x * x), 0, 2147483647)" "fun test(x : int) : int { return clip(x * x, 0, 2147483647); }"
  ; case "clip(r.x, 0.0, 2.0)"
      (record ^ "fun test(r : rec, a : array(rec, 2)) : real { r.x = 1.0; a[0].x = 50.0; return clip(r.x, 0.0, 2.0); }")
  ; case "clip(y, 0.0, 2.0)"
      ( record
      ^ "fun test(r : rec, a : array(rec, 2)) : real { r.x = 70.0; val y = a[0].x; r.x = 1.0; return clip(y, 0.0, \
         2.0); }" )
  ; case "clip(y, 100, 200)"
      "fun test(x : int) : int { val y = 1; val z = 0; if (x > 0) { val y = 100; z = z + y; } else { val y = 200; z = \
       z + y; } return clip(y, 100, 200) + z; }"
  ; case ~verdict:"without NaN" "clip(m, 0.0, 1.0)"
      "fun test(x : real, y : real) : real { val a = clip(x, 0.0, 1.0); val b = clip(y, 5.0, 6.0); val m = min(a, b); \
       return clip(m, 0.0, 1.0); }"
  ; case "clip(y, -3.0, -2.0)"
      "fun test(x : real) : real { val a = clip(x, 0.0, 0.1); val y = a - 2.1; return clip(y, -3.0, -2.0); }"
  ; case "clip(r.x, 0.0, 1.0)"
      (record ^ "external ext() : rec \"ext\";\nfun test() : real { val r = ext(); return clip(r.x, 0.0, 1.0); }")
  ; case "clip(r.x, 0.0, 1.0)" (record ^ "fun test(r : rec) : real { return clip(r.x, 0.0, 1.0); }")
  ; case ~fixed:true "clip(sin(x), -1.001x, 1.001x)" "fun test(x : real) : real { return clip(sin(x), -1.001, 1.001); }"
  ; case "max((1.0 / b), 0.0)" "fun test(i : int) : real { val b = -real(clip(i, -1, 0)); return max(1.0 / b, 0.0); }"
  ; case ~verdict:"always" "clip(_ctx.phase, 0.0, 1.0)"
      "fun test(x : real) : real { mem phase; phase = phase + clip(x, 0.0, 0.5); if (phase > 1.0) { phase = phase - \
       1.0; } return clip(phase, 0.0, 1.0); }"
  ; case ~verdict:"always" "_ctx.buffer[_ctx.pos]"
      "fun test(x : real) : real { mem buffer : array(real, 16); mem pos; pos = (pos + 1) % 16; buffer[pos] = x; \
       return buffer[pos]; }" ]

let checkRangeCase ({check; verdict; fixed; code} : range_case) _ =
  let args =
    { test_arguments with
      Args.files= [Code ("known.vult", code)]
    ; roots= ["Known.test"]
    ; dranges= true
    ; real= (if fixed then Fixed else Float)
    ; code= CppCode }
  in
  let lines = function Args.Message text -> CCString.lines text | _ -> [] in
  let results = Driver.Cli.driver args in
  let isCheck line = CCString.suffix ~suf:("  Known_test  " ^ check) line in
  match List.filter isCheck (List.concat_map lines results) with
  | [] ->
      assert_failure ("The report does not have the check " ^ check)
  | found ->
      let isExpected line = CCString.prefix ~pre:(verdict ^ " ") line in
      if not (List.for_all isExpected found) then
        assert_failure (Printf.sprintf "'%s' was expected\n%s\n\n%s" verdict (String.concat "\n" found) code)

(* {1 Known bugs} *)

type known_bug = {title: string; source: string; expression: string}

(* The programs with a wrong result that is not fixed yet. The test fails when the bug is gone, so that the
   list stays accurate. *)
let known_bugs =
  [ { title= "saturated_sum"
    ; source= "fun test(a : int) : int { return int((int16(a) + int16(10000)) - int16(10000)); }"
    ; expression= "Known.test(30000)" } ]

let checkKnown ({title; source; expression} : known_bug) _ =
  match check ~reduces:false {name= "known.vult"; code= source; includes= []} [expression] with
  | Changed _ ->
      ()
  | Invalid msg ->
      assert_failure msg
  | Correct ->
      assert_failure (title ^ " gives the right result now, remove it from known_bugs")

let get (files : Differential.program list) =
  "pass_semantics"
  >::: List.map (fun (p : Differential.program) -> Filename.basename p.file >:: checkFile p) files
       @ List.map (fun (p : Differential.program) -> "ranges_" ^ Filename.basename p.file >:: fileRanges p) files
       @ List.init batches (fun i ->
           Printf.sprintf "random_ranges_%d" (i + 1) >: test_case ~length:Long (randomRanges i) )
       @ List.mapi (fun i case -> Printf.sprintf "ranges_case_%d" (i + 1) >:: checkRangeCase case) range_cases
       @ List.map (fun bug -> bug.title >:: checkKnown bug) known_bugs
       @ List.init batches (fun i -> Printf.sprintf "random_%d" (i + 1) >: test_case ~length:Long (randomBatch i))
