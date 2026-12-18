# ADR-22584: A user type written in a signature or a declaration is resolved once per site

- **Status**: Accepted (maintainer (via project chat, 2026-12-18 11:54 JST); proposed 2026-12-18)
- Date: 2026-12-18
- Issue: [#22584](https://github.com/tokuhirom/mutsu/issues/22584)
- Extends: [ADR-21102](21102-a-routines-return-type-is-resolved-once-per-routine.md) (a routine's
  return type resolved once per routine per registry generation), to parameter and declaration
  constraints.
- Related: #22407 (the two env walks of a typed declaration, absorbed here), #21074 (Anton's
  application benchmarks), #17331 (the instance type-check memo, `type_accepts_memo.rs`).

## Decision question

Should the user type written in a positional parameter (`sub f(Trie $t)`) and in a typed
declaration (`my Trie $t = ...`, `my Trie %h`) be resolved once per site and registry
generation, using ADR-21102's capture-freeness and cache, instead of being looked up by name in
the running scope on every execution? And should a sub with such a parameter then stay on the
light call path?

## 1. Context

Measured on main `1cad6ab9` (profiling build, callgrind, slope N = 2000 → 6000, Ir per
execution, inside a sub called in a loop; `C` is a plain user class):

| construct | typed | untyped |
| --- | ---: | ---: |
| `sub f(C $x) { $x }; f($c)` | 32.2k | 4.5k |
| `method m(C $x) { $x }` (for comparison) | 12.1k | 12.3k |
| `my C $z = $x` | 18.0k | 4.6k |
| `my Int $z = $x` | 8.5k | 4.6k |
| `my C %h; %h<x> = $c` | 58.1k | 27.8k |

The Anton-benchmark thread measured the same shapes in ML::TriesWithFrequencies (main
`2770f433`): `my Trieish $z = $u` costs 11.8k against 1.9k, and a store into a `Trieish`-typed
hash costs 29.5k against 6.5k. Type-related inclusive cost is about 10% of Trie-creation and 5% of
Grid-graph. Graph declares 79 user-typed positional parameters and ML::TriesWithFrequencies 35.

The cost has two sources.

1. **The sub leaves the light path.** `light_signature_static_ok` admits a parameter constraint
   only when `is_fast_type_name` accepts it (built-in types). Any user type sends every call to
   `call_compiled_function_named_inner` and the general binder (~22k Ir), which then runs
   `resolved_type_capture_name` and `type_matches_value_checked` by name. The method fast binder
   has no such gate, which is why the method row shows no penalty.
2. **The name is resolved again on every execution.** A typed `my` runs `SetVarTypeScoped` and the
   declaration's `TypeCheck`. Both ask `type_decl_constraint_is_plain_user_type`: a capture probe,
   a package-alias probe and the two env walks of `decl_type_name_rebound_in_env` (#22407, ~1.4k
   for the pair). The check's memo key then reads the scope again (`admitted_type_names_itself` →
   `type_name_binding_sym`, an env walk), and the declaration interns about eight symbols.
   `TypeDeclSiteCaches` already remembers the registry half per site; the scope half runs on every
   hit.

ADR-21102 solved the same problem for return types. It records at compile time whether a spec can
name a per-activation binding (`return_spec_capture_free`). For a spec that cannot, it caches the
resolved spec and the memo's type key per routine, keyed by `(def_package, registry write
generation)`. §2.2 of that ADR argues why the scope reads it skips can only reach bindings that
every activation shares. Since then, a routine with such a return type has stayed on the light
path (its §2.5). The argument does not depend on the spec being a return type.

## 2. Decision

### 2.1 Capture-freeness for every written constraint

The compiler records, for each positional parameter constraint and each typed declaration's
constraint, the flag ADR-21102 §2.1 defines, computed by the same function
(`return_spec_capture_free`, renamed to `type_spec_capture_free`). It is computed in the scope
where the constraint is written: a parameter's flag sees the routine's own signature and every
enclosing scope; a declaration's flag sees the enclosing blocks too. The rules are unchanged:
code compiled under `EVAL` gets `false`, and so does any name the compiler cannot classify.

- A parameter's flag lives in a per-routine bit set on `CompiledFunction`
  (`param_spec_capture_free`, one bit per positional parameter, up to 64; a routine with more
  positional parameters keeps the general binder for them).
- A declaration's flag is an operand bit of `SetVarTypeScoped`, so the op carries it with no
  side lookup.

Both flags are encoded in the precompiled bytecode, as `return_spec_capture_free` is.

### 2.2 One cached resolution per site

For a site whose flag is `true` and whose spelling is a plain type name (no smiley other than
`:D`, no coercion, no parameterization in the first slice), the resolution and the memo's type
key are computed on the first execution of a registry generation and stored per site:

- for a parameter, in the routine's per-code side table that already holds ADR-21102's return
  entry, one word per positional parameter, keyed by `(def_package, generation)`;
- for a declaration, in `TypeDeclSiteCaches`, whose key already is `(generation, package)`.

The entry holds the resolved name's symbol, whether it names a class or role that the #17331
memo admits (no subset, enum, native type or `Mu`), and the memo type key. A hit skips the
capture and package-alias probes, `decl_type_name_rebound_in_env`, `admitted_type_names_itself`,
and the interning. ADR-21102 §2.2's argument covers the skipped scope reads, because a flag that
is `true` excludes every per-activation binding of the name. Any registry write moves the
generation and re-resolves on the next execution.

### 2.3 The check

With a cached entry, the bind or declaration check is the #17331 memo probe on
`(memo_receiver_key(value), type key)`. On a miss, the existing check runs and its answer is
recorded, as today. A receiver that the memo does not admit (a Match, a BOOT object, a `Proxy`,
a container) and a constraint that the entry marks as not admitted keep today's full check.
Failure paths are unchanged: a failed check produces the same exception, built by the same code.

### 2.4 The light path takes user-typed positionals

A sub whose positional parameter has a user type, with its flag `true` and a plain spelling, is
admitted by `light_signature_static_ok`. The light binder checks that parameter through §2.3,
with the resolution read from the §2.2 entry. Excluded in the first slice, kept on the general
binder:

- an `is copy` or `is rw` user-typed parameter, whose later assignments need the variable's
  registered constraint, which only the general binder records today;
- a coercion type (`C(Str)`), a `:U`/`:_` smiley, a parameterized type, and a subset (whose
  `where` reads the value, though a subset's own memo may admit it later);
- multi candidates, which already reach the light path through a keyed stage program
  (ADR-18580 D2) with their constraints verified.

Methods are not affected; their fast binder already checks such parameters.

### 2.5 Debug cross-check

As in ADR-21102 §3, a debug build compares every cached resolution against the uncached one and
every memo hit against the full check. A resolution rule added later that this cache does not
know about then fails in CI's `debug-tap` job instead of silently diverging.

### 2.6 What invalidates an entry

An entry is used only while its key still matches: the registry write generation, the
`def_package` (for a declaration, the running package) and the site. Each way a name can change
its meaning is covered by one of these:

- **A type is redefined, augmented or composed**: `augment class C`, a later `class C` in
  another compile unit, a stub completed (`class C { ... }` then the real body), a role composed
  into a class at run time. Each is a registry write, which moves the generation. The next
  execution re-resolves.
- **A runtime mixin** (`$obj does R`, `$obj but R`): it registers the mixin class, a registry
  write, so the generation moves. The receiver's class key also changes, so the memo keys a
  different `(class, type)` pair even before that.
- **A lexical type shadows the name** (`my class C` in an inner block, ADR-0047): the shadowing
  declaration is visible to the compiler, and resolution maps the name to that declaration's
  storage name, which is fixed per declaration. Each site caches what its own scope means. Two
  sites in different scopes never share an entry, because the entry is per site.
- **A `constant`, term or sigilless binding reuses the name** (`my constant C = Int`,
  `my \C = ...`): a `constant` with a bare type name as initializer resolves the same way in every
  activation (ADR-21102 §2.2); any other binding makes the flag `false` at compile time, so the
  site never caches.
- **A type capture** (`::T` in the same or an enclosing signature, a parametric role's
  parameter): the flag is `false`, so the site never caches.
- **`EVAL` code, or code compiled without its enclosing scopes**: the flag is `false`.
- **An import that adds a package alias** (`use` loading a module at run time): it writes the
  registry, which moves the generation.

The debug cross-check (§2.5) is the guard for a rule missing from this list.

### 2.7 When the cache misses

A miss runs exactly today's code: the same resolution and the same full check, then it stores
the entry. The added cost on a miss is one generation compare and one store, a few dozen
instructions against a resolution of several thousand. A site that misses on every execution
alternates between two `def_package`s in one generation (a role method composed into two
classes, called alternately). That site costs what it costs today plus the compare. A program
that writes the registry inside a hot loop (a mixin per iteration) misses every time too, also
at today's cost. Neither case can be slower than today by more than the compare.

For a parameter, the light path is the other change. A sub admitted to it binds through the
light binder instead of the general one. A light binding is never more expensive than the
general binder for the same call, and a call the light binder cannot finish (a failed check
whose error needs the general path's message) already falls back to the general binder today.

### 2.8 Switching it off

`MUTSU_TYPE_SITE_CACHE=off` disables §2.2–§2.4 at run time. With it set, every site resolves as
it does today, and `light_signature_static_ok` refuses user-typed positionals again. The
compile-time flags stay in the bytecode and are ignored, so the switch needs no recompile and is
not part of the precompilation fingerprint. It is meant for bisecting a suspected
miscompile, not for users. It is removed once all three slices have been on `main` for a
release.

## 3. Slices

1. §2.1 for parameters, plus §2.2–§2.4 for subs. Measured on the `sub f(C $x)` micro and Anton's
   Graph and Trie scripts.
2. §2.1–§2.3 for typed scalar declarations (`SetVarTypeScoped` + `TypeCheck`), including the
   Nil seed's type object. Absorbs #22407.
3. Typed `@`/`%` declarations and the element store's check. The store checks against the
   constraint the container carries; it first needs a measurement of how much of the 30k is
   resolution and how much is the container machinery. If resolution is not the bulk, this
   slice is dropped and recorded on #22584.

Each slice lands with a `scripts/bench-det.sh` A/B and the micro's callgrind numbers, naming the
base and head commits it measured.

## 4. Consequences

- A user-typed sub parameter costs one generation compare and one memo probe per call instead of
  the general binder. The expected result is the close condition of #22584: `sub f(C $x)` within
  1.3x of the untyped sub, and `my C $z = $x` within 1.5x of the untyped declaration.
- Expected effect per execution, estimated from the §1 profiles: a user-typed sub call goes from
  ~32k Ir to ~6k (the light call plus one memo probe), and a typed scalar declaration from ~18k to
  ~7k. The estimate is checked by each slice's measurement.
- Expected effect on Anton's benchmarks: type-related inclusive cost is ~10% of Trie-creation
  and ~5% of Grid-graph. If the slices remove about two thirds of it, as the micro numbers
  suggest, Trie-creation drops by ~6% and Grid-graph by ~3%. That is an estimate to be measured
  per slice, not a promise. These scripts are 3.5x–5.8x slower than rakudo, so this ADR is one
  step toward the goal, not the whole gap.
- One more bit set and one operand bit, both in the precompiled format (a format version bump).
- The answer for a given site, value class and registry generation is the same as today. No
  behaviour visible from Raku changes, so there is no new divergence from rakudo.

## 5. Alternatives considered

- **Admit user types to the light path and check them by name.** The light binder would call
  `type_matches_value` with the constraint string. This saves the general binder (~20k) but keeps
  the per-call scope reads (~3–5k), and it needs the same resolution rules as the general binder
  to stay correct (lexical `my class`, `constant` aliases, captures). Without capture-freeness it
  is either unsound or has to re-implement the general binder's resolution. Rejected in favour of
  reusing ADR-21102's proof.
- **A process-wide "name was ever rebound" latch** (#22407's second idea). It would skip the env
  walks only until any module binds a constant or term under a type's name, which large programs
  do. The per-site flag does not have that cliff. Rejected.
- **Resolve at compile time.** The type may be declared later, stubbed, augmented or mixed in at
  run time. The registry generation has to stay in the key, as ADR-21102 §4 found.

## 6. Open questions

- Whether `$x ~~ C` with a bareword type should take the same entry. It already uses the #17331
  memo through `type_object_accepts_resolved`, and the remaining cost (~2.7k) is mostly the
  smartmatch protocol, not resolution. It is left out until a measurement says otherwise.
- Multi-sub dispatch with user-typed candidates (17k–33k per call in the Anton thread's
  measurement) is a dispatch question, not a resolution one, and is out of scope.
