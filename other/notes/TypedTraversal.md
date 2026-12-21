# Plan: one traversal of the typed tree

Status: implemented 2026-12-21 on branch `v1` (steps 1-6). Written the same day, after the review of the
elaboration fixes. The bug below was fixed first on its own (`test/interpreter/generics_lhs_intrinsic.vult`).

## The problem

Every pass over `Typed` expressions and statements spells out the whole tree: one case per
constructor, with the same rebuild code each time. There are now seven copies:

| Pass | Where | Kind | Lines |
|---|---|---|---|
| `resolveTypeIntrinsicsInExp/Stmt` | `typed.ml` | map | ~75 |
| `substituteConstantsInExp/Lexp/Stmt` | `typed.ml` | map | ~90 |
| `contextForChainCallsInExp/Lexp/Stmt` | `typechecking.ml` | fold-map over `env` | ~130 |
| `prescan_generic_calls_in_exp/lexp/stmt` | `elaboration.ml` | fold over `state` | ~55 |
| `process_exp/lexp/stmt_instantiation` | `elaboration.ml` | fold-map over `env * state` | ~110 for the plain cases |
| `zonkExp/Lexp/Dexp` | `subst.ml` | map that also rewrites every type | ~60 |
| `find_in_exp/lexp` | `lsp/vult_lsp.ml` | search pruned by location | ~80 |

The copies drift apart. `resolveTypeIntrinsicsInStmt` never visits the left side of an
assignment, while `substituteConstantsInStmt` does, so this fails:

```vult
fun f(x : 't) : int {
  mem a : array(int, 3);
  a[int(typedefault('t)) + 1] = 5;   // Error: Type intrinsic 'typedefault('t)' was not resolved
  return a[1];
}
fun drive() : int { return f(1.0) + f(2); }
```

## Design

Add to `typed.ml` functions that know the shape of the tree one level deep: they apply a
function to the immediate children of a node, in source order, and rebuild it. A pass is then a
recursive function that handles the constructors it cares about and delegates the rest:

```ocaml
(* Applies [f] to the immediate subexpressions of [e], left to right, threading [acc] *)
val foldMapExpChildren : ('acc -> exp -> 'acc * exp) -> 'acc -> exp -> 'acc * exp

(* The same for the subexpressions and sub-lexps of a lexp *)
val foldMapLexpChildren :
  exp:('acc -> exp -> 'acc * exp) -> lexp:('acc -> lexp -> 'acc * lexp) -> 'acc -> lexp -> 'acc * lexp

(* The same for the expressions, lexps and statements directly inside a statement *)
val foldMapStmtChildren :
     exp:('acc -> exp -> 'acc * exp)
  -> lexp:('acc -> lexp -> 'acc * lexp)
  -> stmt:('acc -> stmt -> 'acc * stmt)
  -> 'acc -> stmt -> 'acc * stmt

(* Pure versions, defined with the ones above *)
val mapExpChildren : (exp -> exp) -> exp -> exp
val mapLexpChildren : exp:(exp -> exp) -> lexp:(lexp -> lexp) -> lexp -> lexp
val mapStmtChildren : exp:(exp -> exp) -> lexp:(lexp -> lexp) -> stmt:(stmt -> stmt) -> stmt -> stmt
```

For example, the type intrinsics pass becomes:

```ocaml
let rec resolveTypeIntrinsicsInExp map (e : exp) : exp =
  match e.e with
  | ETypeIntrinsic {intrinsic; type_param} -> (* resolve, as today *)
  | _ -> mapExpChildren (resolveTypeIntrinsicsInExp map) e

let rec resolveTypeIntrinsicsInStmt map (s : stmt) : stmt =
  let exp = resolveTypeIntrinsicsInExp map in
  let rec lexp l = mapLexpChildren ~exp ~lexp l in
  mapStmtChildren ~exp ~lexp ~stmt:(resolveTypeIntrinsicsInStmt map) s
```

Statements and lexps always go through the helpers, so a pass can't forget the left side of an
assignment again.

### Why one level, and not a visitor

- Each pass keeps an explicit `match` on the constructors it treats specially. The tree is
  rebuilt in one place only.
- The same helper serves pure maps, folds (with an `acc` and the rebuilt node ignored) and
  stateful fold-maps (`acc = env * state`), so no visitor class or functor is needed.
- **Trade-off:** a pass ends in `| _ -> mapExpChildren ...`, so adding a constructor no longer
  produces an exhaustiveness error in every pass, only in the helpers. A new constructor that
  needs special handling (like `ETypeIntrinsic` or `EGenCompanionCall`) has to be checked against
  the passes by hand. To keep this visible, the comment on `exp_d` must list the passes that
  match specific constructors.

### Order

The children are visited left to right, as written in the source. This matters:
`process_exp_instantiation` names instances by visit order, so the names in the generated code
depend on it. The `EGenCall` children are its parameters in declaration order. The elaboration
keeps its own handling of `EGenCall`, which visits the regular arguments before the explicit
generic ones, so it doesn't depend on that order.

## Steps

Every step must leave `make test-fast` passing with no change to the reference files, except
step 2, which fixes the bug above.

1. **Add the helpers** to `typed.ml`, next to `mapCallValues`, which they use for `EGenCall`.
2. **Migrate `resolveTypeIntrinsics*`.** This fixes the left-side bug. Add the example above as
   a regression test in `test/interpreter/` (e.g. `generics_lhs_intrinsic.vult`).
3. **Migrate `substituteConstants*`.**
4. **Migrate `contextForChainCalls*`** in `typechecking.ml`. Only the `ECall` case remains.
5. **Migrate `prescan_generic_calls_in_*`** as a fold that ignores the rebuilt node. Only the
   `EGenCall` case remains.
6. **Migrate the plain cases of `process_*_instantiation`:** `EOp`, `EUnOp`, `EIf`, `EIndex`,
   `EArray`, `ETuple`, `EMember`, `ERecord`, all statements and lexps. Keep `EGenCall`, `ECall`,
   `EGenCompanionCall` and `ETypeIntrinsic` explicit. `process_exp_list` stays for the call
   arguments. This pass lists every constructor in its delegating case instead of `_`, so adding
   a constructor still breaks its compilation.

### Left as they are

- **`zonk*`** rewrites the type of every node and the argument types inside call parameters, not
  only children. It would need type hooks in the helpers, which would make them harder to read
  for every other pass. Revisit only if a second pass needs to rewrite types.
- **The LSP `find_in_exp`** is a search that skips children by location and stops at the first
  hit. A fold-map would visit the whole tree.

## Verification

- `make test-fast`. The generated-code references must not change: instance and temporary names
  depend on the visit order.
- The differential fuzzer used for the elaboration fixes (generic programs against hand-written
  specializations, interpreter and compiled C++). It is in the session scratchpad and is not kept
  in the repository; if it is gone, the test suite and the regression tests have to suffice.
- Size: about 450 lines of traversal become about 100 lines of helpers plus the special cases.
