# ADR-21102: A routine's return type is resolved once per routine, and its check is memoized per receiver class

- **Status**: Proposed
- Related: #21102 (the carrier), #21074 (the benchmark that found it),
  #17331 (the instance type-check memo, `type_accepts_memo.rs`),
  ADR-0047 (lexical types under declaration-site storage names),
  `method_return_fast` (`user_method_probe_memo.rs`, the core-type fast return).

## 1. Context

A routine with a return type that is not a plain core type re-does two
pieces of work on every call:

1. **Resolution.** `resolve_return_spec_in(def_package, spec)` turns the
   written spec into the name the check uses. It runs `resolve_method_type_name`
   (an owner walk of the declaring package) and then
   `resolved_type_capture_name`. For a parameterization, the second step
   re-splits `CArray[Str]` into a `Vec<String>` and asks
   `type_alias_target`, `rebound_type_arg_name` and `lexical_env_remap_name`
   about each argument.
2. **The check.** `enforce_return_type_constraint` calls
   `resolved_type_capture_name` on the already-resolved spec again, and then
   `type_matches_value_checked`. The #17331 memo (`instance_type_accepts`)
   does not apply, because it admits only a nominal name without a
   parameterization.

Measured on a release build at main of 2026-12-13, with 5,000 calls each of
`sub f(--> CArray[Str]) { CArray[Str].new }` and the same sub without a
return type:

| | Ir per call |
| --- | ---: |
| extra cost of the typed call | ~35,000 |
| `resolve_return_spec_in` | ~12,700 |
| `enforce_return_type_constraint` | ~12,000 (`type_matches_value_why` ~6,200; capture resolution again ~4,900) |
| the remainder: the typed call leaves the lean call path for `call_compiled_function_named_inner` | ~10,000 |

Wall clock: the typed loop takes 1.5x the untyped one; on rakudo the check is
almost free. The issue's close condition is ≤ 1.2x.

The existing shortcut, `method_return_fast`, already treats the resolution
of `(owner, spec)` as a fact that holds for one registry generation. It
gates on the process-wide `any_type_capture_seen()` latch and covers only a
spec that names a plain core type. Once any `::T` has been seen anywhere,
which happens as soon as a module such as NativeCall that uses type
captures has loaded, the shortcut is off for the whole process.

### 1.1 Why a memo keyed on the spec text alone is unsound

Resolution reads the callee's scope as well as the registry:

- a lexical type (`my class Foo`) is registered under its declaration-site
  storage name, and two routines of one package can each mean a different
  `Foo` (ADR-0047);
- `constant CA2 = CArray` makes `CA2[uint16]` mean `CArray[uint16]` in that
  scope only;
- a `::T` capture bound by the routine's own signature, or by an enclosing
  routine or parametric role, makes `T` mean a different type on each call.

So the key must name the routine, and a spec that may name a capture must
never be cached.

## 2. Decision

### 2.1 Capture-freeness is a compile-time fact of the routine

The compiler records on each compiled routine whether its return spec can
name a type capture: `return_spec_capture_free`. It is `true` when none of
the spec's names (its base and each type argument, smileys stripped) is a
`::T` declared by the routine's own signature, by any enclosing routine's
signature, or by the parameters of an enclosing role body. The compiler
already tracks the scopes it is in, so this needs no new analysis of the
program, only the names in scope at the declaration.

This replaces the process-wide latch for this purpose. A routine that
cannot see a capture is cacheable even after NativeCall loaded.

### 2.2 The resolved spec is cached on the routine, per registry generation

For a routine whose `return_spec_capture_free` is `true`, the result of
`resolve_return_spec_in` is stored next to the routine's compiled code,
tagged with the registry write generation. The tag is in the same per-code
side table the method-site memo uses (`CompiledCode::method_sites`). A call
in the same generation reuses it. Any registry write (a later class
declaration, an `augment`, a runtime mixin) moves the generation and
re-resolves on the next call.

Lexical remaps and constant aliases are properties of the routine's
declaration scope, which every activation of the same compiled code shares,
so the routine is the right key. The cache stores the resolved name, not a
type object, so a `Proxy` or container result still goes through the full
check (§2.4).

### 2.3 The check of an instance is memoized per (receiver class, resolved spec)

`enforce_return_type_constraint` on a resolved, capture-free spec skips the
second `resolved_type_capture_name`. For a plain instance receiver it then
consults the `instance_type_accepts` memo, extended to admit a
parameterized spec whose resolved name is a registered class or role (for
example the composed class `CArray+{TypedCArray[Str]}` that `CArray[Str]`
names). The admission rules of #17331 otherwise stay as they are: no subset,
no enum, no native type, no smiley that reads definedness unless the memo
key includes it, and no Match or BOOT receiver. A miss runs the existing
check and records its answer.

### 2.4 What stays on the general path

- A spec that may name a capture (`return_spec_capture_free == false`).
- A definite return (`--> 42`) and an enum-value spec, which already
  short-circuit.
- A subset, a coercion type (`--> Int(Str)`), a native type and `Mu` keep
  their current handling.
- A container, `Proxy`, `Nil` or `Failure` result keeps its current
  handling, which runs before the memo is asked.

### 2.5 The lean call path

Once §2.2 makes the resolved spec a per-routine constant, the lean call path
may admit a routine with such a return type and run the §2.3 check there,
instead of falling back to `call_compiled_function_named_inner` for every
typed routine. That is a separate slice, measured on its own. If it does
not pay for itself, it is dropped without changing §2.1–§2.4.

## 3. Consequences

- A typed routine that cannot see a capture pays one generation compare and
  one memo probe per call instead of two resolutions and a full type check.
  Expected: the #21102 repro's typed loop within the 1.2x close condition.
  This must be confirmed by measurement before the issue closes.
- The answer for a given routine, value class and registry generation is
  the same as today. The debug build cross-checks a memo hit against the
  uncached check, as the method-site lane does, so a resolution rule added
  later that the cache does not know about fails in CI's `debug-tap` job
  instead of silently diverging.
- A new per-routine compiled field and one more side table that must be
  invalidated with the registry generation.
- No change in behaviour visible from Raku code, so no new divergence from rakudo.

## 4. Alternatives considered

- **Memoize `(def_package, spec, generation)`.** Rejected: two routines of
  one package can resolve the same text to different lexical types (§1.1).
- **Gate on the process-wide `any_type_capture_seen()` latch**, as
  `method_return_fast` does. Rejected for this purpose: the latch is set by
  any module that uses a capture, so the cache would be off in exactly the
  programs that have parameterized return types (NativeCall users).
- **Resolve the spec at compile time.** Rejected: the named type may be
  declared later, stubbed, or composed at run time, and an `augment` can
  change the answer. The registry generation has to be part of the key.
- **A per-call-site inline cache.** Rejected: the cost is in the callee's
  return path, which all call sites share; a per-routine cache covers every
  caller with one entry.

## 5. Open questions

- Whether `method_return_fast` should move to the same per-routine
  capture-freeness instead of the global latch. It is the same question for
  core types. Left out of this decision to keep its scope to #21102.
- Whether the methods' finalize path (`finalize_method_result`) takes the
  same cache in the same slice or a follow-up. It shares
  `enforce_return_type_constraint`, so §2.3 applies to it at once; §2.2
  needs the method's compiled code as its key.
