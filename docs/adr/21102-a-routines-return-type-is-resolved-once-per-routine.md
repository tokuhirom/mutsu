# ADR-21102: A routine's return type is resolved once per routine, and its check is memoized per receiver class

- **Status**: Accepted (2026-12-13, by tokuhirom)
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
   `type_matches_value_checked`. Since 57157bea (2026-12-13 00:53 UTC) the
   #17331 memo (`instance_type_accepts`) admits a parameterized spec, and it
   does hit here: in the profile below `type_matches_value_why_uncached` runs
   10 times in 5,000 calls. What remains is the memo's *key*.
   `parameterized_memo_type_key` reads the running scope on every check: it
   splits the spelling, and for each name (`NativeCall::Types::CArray`,
   `Str`) runs `admitted_type_names_itself` (a capture lookup and a
   scope-binding lookup, ~1,400 Ir each) and interns symbols; with
   `memo_receiver_key` that is ~6,200 Ir per call.

Measured on a release build at main `60b332de` (2026-12-13 04:09 UTC, after
57157bea), with 5,000 calls each of
`sub f(--> CArray[Str]) { CArray[Str].new }` and the same sub without a
return type:

| | Ir per call |
| --- | ---: |
| extra cost of the typed call | ~35,000 |
| `resolve_return_spec_in` | ~12,700 |
| `enforce_return_type_constraint` | ~12,000 (`type_matches_value_why` ~6,200, of which the memo key's scope lookups ~2,800, `memo_receiver_key` ~900, splitting and interning ~1,500; capture resolution again ~4,900) |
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

- the same compiled code runs with different `def_package`s: a role's
  method composed into two classes is called with each class as its
  package (`data.package` in `vm_closure_dispatch.rs`), and
  `resolve_method_type_name` walks that package's owners, so `--> Inner`
  can mean `A::Inner` in one class and `B::Inner` in the other.

So the key must name the routine and its `def_package`, and a spec that may
name a capture must never be cached.

## 2. Decision

### 2.1 Capture-freeness is a compile-time fact of the routine

The compiler records on each compiled routine whether its return spec can
name a type capture or another per-activation binding:
`return_spec_capture_free`. Each of the spec's names (its base and each type
argument, smileys stripped) is looked up in every scope that encloses the
declaration, innermost first: the routine's own signature, then each
enclosing block's signature, pointy blocks and bare blocks included, each
enclosing routine's signature, and the parameters of an enclosing role body.
The flag is `true` only when every name is either

- not declared in any of those scopes (it names a package or global type,
  whose meaning is the registry's), or
- declared there by a type declaration (`my class`, `my role`, ...), or by a
  `constant` whose initializer is a bare type name.

Anything else makes it `false`: a `::T` capture, a sigilless parameter or
`my \X` term, a `constant` with any other initializer, a name the compiler
cannot classify. When in doubt, the flag is `false`.

The enclosing pointy block matters. In

```raku
my @r = (Int, Str).map(-> ::T { sub (--> T) { 42 } });
@r[0](); @r[1]()
```

the two subs share one compiled body, but `T` is `Int` for the first and
`Str` for the second. raku and today's mutsu both reject the second call
with a type error, and the flag must be `false` so that the cache cannot
reuse the first answer.

Code compiled by `EVAL` is not assumed to know the declarations of the
scope it runs in: its compiler sees the EVAL text, not the enclosing
signatures. So every routine compiled inside an `EVAL` gets `false`, and so
does any other compile unit whose enclosing scopes the compiler does not
see.

This replaces the process-wide latch for this purpose. A routine that
cannot see a capture is cacheable even after NativeCall loaded.

### 2.2 The resolved spec is cached on the routine, per registry generation

For a routine whose `return_spec_capture_free` is `true`, the result of
`resolve_return_spec_in` is stored next to the routine's compiled code,
keyed by `(def_package, registry write generation)`. The entry is in the
same per-code side table the method-site memo uses
(`CompiledCode::method_sites`). It holds one entry: a call with the same
`def_package` in the same generation reuses it, and any other call
re-resolves and replaces it. Any registry write (a later class declaration,
an `augment`, a runtime mixin) moves the generation and re-resolves on the
next call. A role method composed into several classes therefore stays
correct; it only misses when calls alternate between classes. If
measurement shows such alternating calls matter, the entry may grow into a
small fixed array keyed the same way, without changing anything else here.

The entry follows the synchronization the method-site memo already uses
(`MethodSiteCaches`, `src/value/method_site.rs`): a per-chunk table built
once, each word behind its own lock and tagged with the interpreter's
registry write generation, which starts in a range of its own per
interpreter, so another thread's interpreter never reads a word it did not
fill as current. A cloned chunk starts cold.

Resolution reads the environment through three paths. For a routine whose
flag is `true`, each of them can only reach a binding that every activation
of the routine shares:

- `lexical_env_remap_name` maps a bare name to the storage name of a
  `my class` (ADR-0047). The storage name carries the declaration's id,
  which is fixed when the declaration is compiled, so each activation of the
  same code reads the same storage name.
- `rebound_type_arg_name` follows a term binding of a type argument
  (`my constant Int = Str`, #21586). §2.1 admits only a `constant` whose
  initializer is a bare type name, so the binding names the same type in
  every activation.
- `resolve_type_alias_chain` follows `constant CA2 = CArray` chains. Every
  link is again such a `constant`, or a package or global name whose meaning
  only a registry write changes.

The memo's key (§2.3) reads the scope through `admitted_type_names_itself`
and `type_name_binding_sym`, which ask the same bindings, so the same
argument covers it.

If mutsu ever answered one of these lookups from a binding that is not in
the routine's lexical scope (a caller's lexical leaking into the callee's
env), today's per-call answer would depend on the caller. The debug
cross-check in §3 would then fail in CI instead of the cache freezing one
caller's answer.

The cache stores the resolved name, not a type object, so a `Proxy` or
container result still goes through the full check (§2.4).

### 2.3 The memo's type key is computed once per routine

The #17331 memo already answers the check of an instance against a
parameterized spec (57157bea). What it costs per call is its type key
(`parameterized_memo_type_key`), which re-reads the scope for every name of
the spelling, and the second `resolved_type_capture_name` before it.

For a routine whose flag is `true`, the §2.2 entry also stores that type
key, computed on the first call of the generation in the routine's own
scope, or `None` when the memo refuses the spec.
`enforce_return_type_constraint` on such an entry skips the second
`resolved_type_capture_name`. For a receiver that `memo_receiver_key`
admits, it then probes `instance_type_accepts` with the stored type key
directly. A miss runs the existing check and records its answer, as today.
The memo's admission rules do not change: no subset, no enum, no native
type, no smiley that reads definedness, no Match or BOOT receiver, and a
parameterized spec only against a plain instance.

This applies to subs and to methods alike, because both call
`enforce_return_type_constraint`; the entry is keyed by the compiled code of
whichever routine is returning (§5).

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
- Each slice lands with a `scripts/bench-det.sh` A/B and the #21102 repro's
  callgrind numbers, and names the base and head commits it measured, as the
  perf-tuning skill requires. The issue's 1.2x close condition is checked
  the same way.
- The answer for a given routine, value class and registry generation is
  the same as today. The debug build cross-checks a memo hit against the
  uncached check, as the method-site lane does, so a resolution rule added
  later that the cache does not know about fails in CI's `debug-tap` job
  instead of silently diverging.
- A new per-routine compiled field and one more side table that must be
  invalidated with the registry generation.
- No change in behaviour visible from Raku code, so no new divergence from rakudo.

## 4. Alternatives considered

- **Memoize `(def_package, spec, generation)` process-wide.** Rejected: two
  routines of one package can resolve the same text to different lexical
  types (§1.1). `def_package` is part of the per-routine key instead.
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

Settled here rather than left open: methods take §2.1–§2.3 in the same
slice as subs. `finalize_method_result` reaches the check through
`resolve_return_spec_in` and `enforce_return_type_constraint` as the sub
path does, and it has the method's compiled code at hand for the key.

## Amendment 1: a typed aggregate attribute's element check (Accepted, 2026-12-22)

- **Status**: Accepted (tokuhirom, 2026-12-22)
- **Issue**: [#22885](https://github.com/tokuhirom/mutsu/issues/22885)

### A1.1 Context

Storing into a typed `%`/`@` attribute (`has Node %.children; %!children =
%ch`) checks every element against the declared element type. The check runs
in `type_matches_value_memo` (`elem_type_memo.rs`), whose class memo lives
for one element loop only. A one-element hash, the shape of
ML::TriesWithFrequencies' `setChildren`, therefore pays the full scope reads
of `type_matches_value_why` (`admitted_type_names_itself`,
`term_binding_sym`, `type_name_binding_sym`) on every store: about 8k of the
16.5k instructions of the whole `setChildren` call on the spec tier, which
makes the call 2.2x Rakudo's (2.44 us vs 1.13 us). The instance memo of
#17331 already holds the answer. What each store repeats is the scope read
that admits the constraint's name to that memo, which is the §2.3 cost of a
return check before this ADR.

### A1.2 Decision

The §2.2-§2.3 treatment (resolve once, then probe the memo with a stored
key) is extended from a routine's return spec to a class attribute's element
type. The name is resolved where Raku resolves it: in the scope that declares
the class, not in the scope that stores into the attribute.

1. **The element type is resolved when the class is composed.** The class
   declaration runs in its declaring scope. When it registers a typed `%`/`@`
   attribute, it resolves the element type's spelling there and records the
   result on the attribute as a type storage symbol. A lexical type
   (`my class Node`) records its ADR-0047 storage key, read from the
   declaring scope's lexical type binding (`bound_lexical_type_storage`). A
   package or core type records its name. Nothing is recorded, and every
   store keeps today's per-store check, when the spelling is not a plain
   nominal name or a parameterization of plain names, or when a name in it
   is a type capture, a constant, a sigilless or other term. The same holds
   when it is a role parameter: an attribute a role contributes keeps the
   per-store check.
2. **The key is computed once per (class, attribute, generation).** The
   first typed store of a registry generation computes the instance memo's
   type key from the recorded storage symbol. Admission uses the registry
   alone (`nominal_memo_type_admitted` without its scope read, which the
   storage symbol makes unnecessary). The key goes in a side table in the
   `caches` subsystem, stamped with the registry write generation. The table
   is keyed by the class's registry key, which for a lexical class is its
   ADR-0047 storage key, so two lexical classes of one spelling never share
   an entry, and by the attribute name. Later stores check each element with
   `type_matches_keyed`, which is one memo probe for an admitted receiver. A
   miss runs the check against the storage symbol and records its answer.
3. **Every element-check site uses it.** These are the spec tier's
   `AttrHashAssign`, the frame's `SetGlobal` store
   (`apply_attr_container_element_type_with`) and the constructor's
   `finalize_typed_container_attr`. None of them reads the storing or
   calling scope for the element type any more, so neither a type shadowed
   in an inner block or closure of a method nor a same-named type in the
   scope that calls `.new` can change the answer or poison the table.
4. **EVAL.** A class declared inside an `EVAL` is composed in its real
   declaring scope like any other, so rule 1 applies to it unchanged; no
   EVAL exclusion is needed, unlike §2.1, which decided at compile time.

The memo's admission rules do not change (§2.3): a subset, an enum, a native
or coercion type, a smiley that reads definedness, and a non-instance
element all keep the full check.

### A1.3 Consequences

- Expected: `setChildren` on the spec tier drops by about 7k instructions
  per call, to about 9k. It must be measured on `trie-merge.raku` and the
  #22885 micro, A/B on one base commit, before #22885 closes.
- The debug build cross-checks a keyed hit against the uncached check of the
  recorded storage symbol, so a resolution rule the key does not know about
  fails in CI's `debug-tap` job.
- Behaviour moves toward rakudo where a store happened in a scope that
  shadows the element type's name: today mutsu resolves the name in the
  storing scope, rakudo in the declaring scope. The slice's tests compare
  these cases with rakudo: a same-named type in an inner block or closure of
  the storing method, a same-named type in the caller of `.new`, and two
  lexical classes of one spelling each with a typed `%` attribute. If any
  case still differs from rakudo after the slice, it is recorded in
  `docs/rakudo-divergences.md` in the same PR.
- One recorded symbol per typed aggregate attribute and one more
  generation-stamped side table.

### A1.4 Alternatives considered

- **Keep the class memo across calls without a scope read.** Rejected: the
  answer would then come from the memo whatever the name means. That is the
  §1.1 hazard.
- **Compute the key in the storing body's scope, gated by compile-time
  flags on the attribute and the body** (this amendment's first draft).
  Rejected in review: a body that declares nothing can still sit inside a
  block or closure that shadows the name, and the constructor's check has
  no storing body at all, so the key's scope would be the caller of `.new`.
  A wrong key would then answer every later store.
- **Record the resolution at compile time.** Rejected: a lexical type's
  storage key is created when its declaration runs, and a class declared in
  a routine gets a fresh one per activation; only composition sees the right
  one. Composition also moves the registry generation, so the side table
  needs no other invalidation.
