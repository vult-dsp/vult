# Vult in one page

Vult is a language for audio and signal processing. A program is compiled to C++, JavaScript, Lua,
Java, Julia, Python or Zig. The functions process one sample per call and keep their state in `mem`
variables. There are no pointers and no imports.

## Commands

    vult file.vult -check                       report the errors and warnings
    vult file.vult -run-tests                   run the functions tagged with @[test]
    vult file.vult -eval "File.name(1.0)"       evaluate an expression
    vult file.vult -sig                         print the declarations with their types
    vult file.vult -code cpp -o output          generate code (cpp, js, lua, java, julia, python, zig)

Add `-i path` for each directory with modules, `-samplerate 44100` when the evaluated code calls
`samplerate()`, and `-format json` to get the results as JSON. The exit code is 1 when there are
errors or failed tests.

`-eval` and `-run-tests` also report the place, the values and the calls of these problems:

- an index out of the range of its array, which stops the evaluation. The generated code does not check it.
- the first operation that gives NaN, when the result has NaN or the test fails
- an input outside of the range of a table, when the generated code gives another value. They evaluate the
  original function, not the table.

## Functions and variables

```vult
constant gain = 0.5;

// The types can be omitted when they can be inferred
fun scale(x : real, amount : real) : real {
   val result = x * amount;   // local variable
   result = result * gain;    // variables can be modified
   return result;
}

fun swap(a : real, b : real) { return b, a; }

fun difference(a : real, b : real) : real {
   val x, y = swap(a, b);
   return x - y;
}
```

- A function has to be declared before the functions that use it.
- Statements end with `;`.
- Outside of the functions there are only constants, types, enumerations and external functions.

## Types

| Type | Literals |
|------|----------|
| `real` | `1.0`, `0.5` |
| `int`, `int16` | `1`, `-3` |
| `fix16` (fixed point) | `1.0x` |
| `bool` | `true`, `false` |
| `string` | `"text"` |
| `array(real, 4)` | `[1.0, 2.0, 3.0, 4.0]` |

The numbers are never converted automatically: write `2.0 * x` for a `real` and convert the
variables with `real(n)`, `int(x)` or `fix16(x)`.

```vult
type point {
   val x : real;
   val y : real;
}

enum shape { Sine, Square }

fun norm(p : point) : real { return sqrt(p.x * p.x + p.y * p.y); }

fun distance(x : real, y : real) : real {
   val p = point { x = x, y = y };
   return norm(p);
}

fun wave(kind : shape, phase : real) : real {
   match (kind) {
      Sine -> return sin(2.0 * pi() * phase);
      _ -> return if phase < 0.5 then 1.0 else -1.0;
   }
}
```

## Memory

A `mem` variable keeps its value between calls and starts at zero. A value given in its declaration
is assigned on **every** call, so `mem x = 0.0;` resets it. The functions joined with `and` share the
memory. Use `@[init]` to set the initial values.

```vult
fun smooth(input : real) : real {
   mem state, amount;
   state = state + (input - state) * amount;
   return state;
}
and setAmount(value : real) { amount = clip(value, 0.0, 1.0); }
and default() @[init] { amount = 0.1; }

// Every call has its own memory, unless the calls have the same name before ':'
fun stereo(left : real, right : real) {
   return l:smooth(left), r:smooth(right);
}

// Calls the functions of the same instance
fun configured(input : real, value : real) : real {
   s:setAmount(value);
   return s:smooth(input);
}
```

## Control flow

```vult
fun sum(values : array(real, 4)) : real {
   val total = 0.0;
   iter (i, size(values)) { total = total + values[i]; }
   return total;
}

fun wrap(x : real) : real {
   while (x >= 1.0) { x = x - 1.0; }
   if (x < 0.0) { x = x + 1.0; } else { x = x * 1.0; }
   return x;
}

fun sign(x : real) : int { return if x < 0.0 then -1 else 1; }
```

`if` is a statement with parentheses and braces, or an expression with `then` and `else`. The
operators are `+ - * / %`, `== <> < > <= >=`, `&& ||` and, for integers, `& | ^ << >>`. The negation
is `not(x)`. There is no `!=`, `!x`, `+=`, `++`, `for`, `switch` or `? :`.

The integers have 32 bits and wrap around in every target language. `int(x)` rounds towards zero. The
C++ code has to be compiled with `-fwrapv` if it depends on the wrapping.

A local variable cannot have the name of an argument, or of a variable of an enclosing block.

Records, arrays and lists are values: after `val q = p;`, changing `q` does not change `p`. The arguments
of a function are the exception: a function that changes an array, record or list argument changes the one
of the caller.

## Tests

A test has no arguments. It returns a `bool`, or a value that is compared with `expected`. Each test
starts with new memory, and the tests are not part of the generated code.

```vult
fun counter() : int { mem count; count = count + 1; return count; }

fun starts_at_one() @[test(expected = 1)] { return counter(); }

fun third_call() @[test(expected = 3)] {
   val last = 0;
   iter (_i, 3) { last = counter(); }
   return last;
}

fun half() @[test(expected = 0.333, tolerance = 0.001)] { return 1.0 / 3.0; }

fun grows() @[test] { return counter() > 0; }
```

## Modules

Every file is a module with the name of the file: the function `smooth` in `util.vult` is used as
`Util.smooth(x)`. The files are looked up next to the main file and in the paths given with `-i`.

## Tables and external functions

```vult
// Replaced by a table. Inputs outside of the range are clipped, unless it has 'bound_check = false'. The tables of
// reals with 'order = 1' continue with the slope of the last cell, which is faster: use 'bound_check = true' to clip.
fun sineTable(x : real) : real @[table(min = 0.0, max = 1.0, size = 128)] { return sin(2.0 * pi() * x); }

fun sine(phase : real) : real { return sineTable(clip(phase, 0.0, 1.0)); }

// A function written in the target language
external fastTanh(x : real) : real "fast_tanh";
```

The compiler warns when a table differs from its function by more than 1% of the range of its results, and proposes a
`size`. Use `max_error` to accept more or less, e.g. `max_error = 0.05` for 5%.

A table function has one argument. `@[save]` after a `mem` variable includes it in the saved state.

## Builtin functions

- Math: `abs`, `min`, `max`, `clip(x, low, high)`, `floor`, `ceil`, `sqrt`, `pow`, `exp`, `log`,
  `log10`, `sin`, `cos`, `tan`, `asin`, `acos`, `atan`, `atan2`, `sinh`, `cosh`, `tanh`
- Conversions: `real`, `int`, `int16`, `fix16`, `bool`, `string`
- Values: `pi()`, `eps()`, `samplerate()`, `random()` (a `real`), `irandom()` (an `int`)
- Others: `not(x)`, `size(array)`, `length(string)`, `wrap_array`
- Lists, of type `list(real)`: `list_append(l, x)`, `list_get(l, i)`, `list_set(l, i, x)`,
  `list_insert(l, i, x)`, `list_remove(l, i)`, `list_clear(l)`, `list_reserve(l, n)`,
  `list_size(l)`, `list_capacity(l)`
