(*
   The MIT License (MIT)

   Copyright (c) 2014 Leonardo Laguna Ruiz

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

(** Seconds of audio that every program calculates *)
let time = 20.0

(** Samples calculated before the measurement. It is the same number in every language, so that all of them measure the
    same part of the signal. The input of every program is the ramp [(i % 1024) / 1024], which has no rounding errors with
    32 or 64-bit numbers. *)
let warmup = 10240

(** Header function *)
let implPre (args : Util.Args.args) : Pla.t =
  let output = Option.value args.output ~default:"output" in
  {%pla|
#include "<#output#s>.h"
#include "vultin.hpp"
#include <time.h>
#include <stdio.h>
|}

let implPost (args : Util.Args.args) : Pla.t =
  let real = if args.real = Fixed then "fx" else "fl" in
  let input = if args.real = Fixed then "float_to_fix(ramp)" else "ramp" in
  let module_name = Common.moduleName args in
  {%pla|
int main(void)
{
   <#module_name#s>_process_type data;
   <#module_name#s>_process_type_init(data);
   <#module_name#s>_default(data);
   float time = <#time#f>;
   int samples = 44100 * (int)time;
   int warmup = <#warmup#i>;
   for (int i = 0; i < warmup; i++)
   {
      float ramp = (float)(i % 1024) / 1024.0f;
      <#module_name#s>_process(data, <#input#s>);
   }
   volatile float acc = 0.0f;
   clock_t start = clock();
   for (int i = warmup; i < warmup + samples; i++)
   {
      float ramp = (float)(i % 1024) / 1024.0f;
      acc += <#module_name#s>_process(data, <#input#s>);
   }
   clock_t diff = clock() - start;
   float sec = (diff * 1000.0f / CLOCKS_PER_SEC) / 1000.0f;
   printf("<#module_name#s>\tC++ <#real#s>\t%f ms/s\n", (sec / time) * 1000.0);
   return 0;
}
|}

let generateC (args : Util.Args.args) : (Pla.t * Pla.t) * (Pla.t * Pla.t) =
  ((implPre args, implPost args), (Pla.unit, Pla.unit))

let luaPost (args : Util.Args.args) =
  let module_name = Common.moduleName args in
  {%pla|
     -- Performance measurement with LuaJIT detection
     local engine = isLuaJIT and "LuaJIT" or "Lua"

     data = <#module_name#s>_process_type_alloc()
     <#module_name#s>_default(data)
     time = <#time#f>
     samples = 44100 * time

     -- Warm up - run some samples to allow the JIT compilation
     local warmup = <#warmup#i>
     for i = 0, warmup - 1 do
        <#module_name#s>_process(data, (i % 1024) / 1024.0)
     end

     local start = os.clock()
     local acc = 0.0
     for i = warmup, warmup + samples - 1 do
        acc = acc + <#module_name#s>_process(data, (i % 1024) / 1024.0)
     end
     local finish = (os.clock() - start) * 1000.0
     print(string.format("<#module_name#s>\t%s\t%.2f ms/s", engine, finish / time))
     |}

let generateLua (args : Util.Args.args) = (Pla.unit, luaPost args)

let jsPostWithLabel (args : Util.Args.args) (label : string) =
  let module_name = Common.moduleName args in
  {%pla|
var data = this.<#module_name#s>_process_type_alloc();
this.<#module_name#s>_default(data);
var time = <#time#f>;
var samples = 44100 * time;

// Warm up - run some samples to allow the JIT compilation
var warmup = <#warmup#i>;
for (var i = 0; i < warmup; i++) {
  this.<#module_name#s>_process(data, (i % 1024) / 1024.0);
}

var acc = 0.0;
var start = process.hrtime.bigint();
for (var i = warmup; i < warmup + samples; i++) {
  acc += this.<#module_name#s>_process(data, (i % 1024) / 1024.0);
}
var finish = Number(process.hrtime.bigint() - start) / 1000000 / time;
console.log(`<#module_name#s>\t<#label#s>\t${finish.toFixed(2)} ms/s`)
|}

let jsPost (args : Util.Args.args) = jsPostWithLabel args "Js"

let jsBunPost (args : Util.Args.args) = jsPostWithLabel args "Bun"

let generateJs (args : Util.Args.args) = (Pla.unit, jsPost args)

let generateJsBun (args : Util.Args.args) = (Pla.unit, jsBunPost args)

let juliaPost (args : Util.Args.args) =
  let module_name = Common.moduleName args in
  {%pla|
# Performance measurement for <#module_name#s>
function measure_performance()
    # Initialize the process state
    data = <#module_name#s>_process_type_alloc()
    <#module_name#s>_default(data)

    # Setup timing parameters
    time_seconds = <#time#f>
    sample_rate = 44100
    samples = Int(sample_rate * time_seconds)

    # Warm up - run some samples to allow the JIT compilation
    warmup = <#warmup#i>
    for i in 0:(warmup - 1)
        <#module_name#s>_process(data, (i % 1024) / 1024.0)
    end

    # Actual performance measurement
    start_time = time_ns()
    acc = 0.0

    for i in warmup:(warmup + samples - 1)
        acc += <#module_name#s>_process(data, (i % 1024) / 1024.0)
    end

    elapsed_ns = time_ns() - start_time
    elapsed_seconds = elapsed_ns / 1_000_000_000
    ms_per_second = (elapsed_seconds / time_seconds) * 1000.0

    println("<#module_name#s>\tJulia\t$(round(ms_per_second, digits=2)) ms/s")

    # Return accumulated value to prevent dead code elimination
    return acc
end

# Run the performance measurement
measure_performance()
|}

let generateJulia (args : Util.Args.args) = (Pla.unit, juliaPost args)

let javaPost (args : Util.Args.args) =
  let module_name = Common.moduleName args in
  let class_name =
    match args.output with
    | Some output ->
        String.capitalize_ascii (Filename.basename (Filename.remove_extension output))
    | None ->
        "VultCode"
  in
  {%pla|
public class <#module_name#s>Perf {
    public static void main(String[] args) {
        <#class_name#s> vult = new <#class_name#s>();
        <#class_name#s>.<#module_name#s>_process_type data = vult.<#module_name#s>_process_type_alloc();
        vult.<#module_name#s>_default(data);

        double time = <#time#f>;
        int samples = (int)(44100 * time);

        // Warm up - run some samples to allow the JIT compilation
        int warmup = <#warmup#i>;
        for (int i = 0; i < warmup; i++) {
            vult.<#module_name#s>_process(data, (i % 1024) / 1024.0f);
        }

        // Actual performance measurement
        long startTime = System.nanoTime();
        double acc = 0.0;

        for (int i = warmup; i < warmup + samples; i++) {
            acc += vult.<#module_name#s>_process(data, (i % 1024) / 1024.0f);
        }

        long endTime = System.nanoTime();
        double elapsedSeconds = (endTime - startTime) / 1_000_000_000.0;
        double msPerSecond = (elapsedSeconds / time) * 1000.0;

        System.out.printf("<#module_name#s>\tJava\t%.2f ms/s\n", msPerSecond);
    }
}
|}

let generateJava (args : Util.Args.args) = (Pla.unit, javaPost args)

let pythonPost (args : Util.Args.args) =
  let module_name = Common.moduleName args in
  {%pla|
# Performance measurement for <#module_name#s>
import time

def measure_performance():
    # Initialize the process state
    data = <#module_name#s>_process_type_alloc()
    <#module_name#s>_default(data)

    # Setup timing parameters
    time_seconds = <#time#f>
    sample_rate = 44100
    samples = int(sample_rate * time_seconds)

    # Warm up - run some samples to allow the JIT compilation
    warmup = <#warmup#i>
    for i in range(warmup):
        <#module_name#s>_process(data, (i % 1024) / 1024.0)

    # Actual performance measurement
    start_time = time.perf_counter()
    acc = 0.0

    for i in range(warmup, warmup + samples):
        acc += <#module_name#s>_process(data, (i % 1024) / 1024.0)

    elapsed_seconds = time.perf_counter() - start_time
    ms_per_second = (elapsed_seconds / time_seconds) * 1000.0

    print(f"<#module_name#s>\tPython\t{ms_per_second:.2f} ms/s")

    # Return accumulated value to prevent dead code elimination
    return acc

# Run the performance measurement
measure_performance()
|}

let generatePython (args : Util.Args.args) = (Pla.unit, pythonPost args)

let zigPost (args : Util.Args.args) =
  let module_name = Common.moduleName args in
  {%pla|
pub fn main() void {
    var data: <#module_name#s>_process_type = undefined;
    <#module_name#s>_process_type_init(&data);
    <#module_name#s>_default(&data);

    const total_time: f64 = <#time#f>;
    const samples: i32 = @intFromFloat(44100.0 * total_time);

    // Warm up - starts from the same state as the other languages
    const warmup: i32 = <#warmup#i>;
    var i: i32 = 0;
    while (i < warmup) : (i += 1) {
        const ramp: f32 = @as(f32, @floatFromInt(@rem(i, 1024))) / 1024.0;
        _ = <#module_name#s>_process(&data, ramp);
    }

    const start = now_ns();
    var acc: f32 = 0.0;
    while (i < warmup + samples) : (i += 1) {
        const ramp: f32 = @as(f32, @floatFromInt(@rem(i, 1024))) / 1024.0;
        acc += <#module_name#s>_process(&data, ramp);
    }
    const elapsed_ns = now_ns() - start;
    const elapsed_s = @as(f64, @floatFromInt(elapsed_ns)) / 1_000_000_000.0;
    const ms_per_s = (elapsed_s / total_time) * 1000.0;

    std.mem.doNotOptimizeAway(acc);
    printResult("<#module_name#s>", ms_per_s);
}
|}

let generateZig (args : Util.Args.args) = (Pla.unit, zigPost args)
