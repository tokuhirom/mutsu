# ADR-19656: A TRIR call to a later `my sub` of the same scope is linked once, by a compile-time proof

- **Status**: Accepted (maintainer decision 2026-11-29, on #19660).
- **Issue**: [#19656](https://github.com/tokuhirom/mutsu/issues/19656), part of
  [#8673](https://github.com/tokuhirom/mutsu/issues/8673) (json-fast-decode).
- **Builds on**: [ADR-0110](0110-typed-resolved-ir-for-statically-typed-routines.md) §3.3
  (static linkage), [ADR-0112](0112-trir-completion-plan-for-beating-rakudo.md) Step 1 (the
  run-time `CallGen` link, `src/trir/gen_link.rs`),
  [ADR-8673](8673-trir-calls-without-an-eager-routine-frame.md) (deferred routine frames,
  inlining).

## 1. Context

A TRIR chunk is compiled where its routine is declared. A call to a routine declared earlier
in the same compile is a `CallTr`, statically linked to the callee's chunk. A call to a
routine declared **later** cannot be one, because the callee has no chunk yet. It is a
`CallGen`, which ADR-0112 Step 1 links at run time:

- The site's first call dispatches by name, with an observer armed.
- If the dispatch reached a routine with a chunk, the site keeps it in a per-interpreter map.
  The map key is `(chunk id, site)`. The stored value records the resolution state the call was
  observed in: `fn_resolve_gen`, the current package, and the running frame's lexical package.
- Every later call recomputes that state, probes the map and compares the two.

The state check is what makes the link sound for an arbitrary name. A call to a package
routine, an import or a builtin can resolve differently when any of those three inputs change.

JSON::Fast's decoder is mutually recursive through `my sub`s of one `module` block:

- `parse-obj` and `parse-array` call `parse-thing`;
- `parse-string` calls `parse-string-slow`, which calls `unjsonify-string`.

Whatever the declaration order, one direction of the recursion is a forward reference.
Measured on main 227fffa1 (release build, `BENCH_DET=1` callgrind, `bench-json-fast-decode`):
- 91,184 such calls per run;
- `try_trir_gen_link` self: 33.6M Ir; `trir_gen_context`: 10.6M Ir inclusive;
- the run's total is 808.6M Ir.

For these sites the state check guards against nothing. A `my sub` name is a lexical binding.
The block that declares the caller also declares the callee, so the call denotes that one
routine wherever and whenever the caller runs. In Raku, nothing at run time can make the site
see a different `&name`:
- a lexical pad entry cannot be rebound;
- `EVAL` and `require` cannot add to an enclosing scope;
- a package or global routine of the same name is shadowed.

The only run-time change that can affect the call is a `wrap`, and the link already checks
for it on every call.

## 2. Decision

### D1. The compiler proves the callee when the declaring scope closes

Each lexical scope of the compiler (`push_dynamic_scope_lexical` /
`pop_dynamic_scope_lexical`, plus a compile's outermost scope) records two things:

- **What it declares under each routine name.** "Linkable" means exactly one plain `my sub`
  that has a TRIR chunk, together with its positional arity and body fingerprint. Every other
  declaration of the name in that scope makes it "declared, not linkable": a second
  declaration, a `multi`, an `our` or `anon` sub, a `proto`, a method, a token, or a `my &name`
  variable.
- **Pending sites.** These are the `CallGen` sites of the chunks compiled for routines it
  declares. Excluded are qualified names and the routine's own frame-lexical subs, which it
  inlines.

When a scope closes, every declaration in it is final. For each pending site:

- if the scope declares the site's name as linkable, with the call's arity, the compiler records
  the callee's fingerprint on the site (`TrInnerCall::forward`);
- if the scope declares the name in any other way, the proof fails and the site is dropped;
- if the scope does not declare the name, the site moves to the enclosing scope. This is the
  lexical lookup continuing outward.

A routine body compiled by its own `Compiler` hands its unresolved sites to the scope the
routine is declared in. A site still pending when a compile's outermost scope closes is
dropped. Its name is resolved by no scope of this compile, so it stays with the keyed link.

A scope that does not own its declarations, such as an inlined synthetic block, merges its
record into the enclosing scope.

### D2. The first call links the site; later calls skip the resolution state

The run time does not trust the fingerprint blindly. The first call of a proved site still
dispatches generically through ADR-0112's observer. If the routine it reached has the proved
fingerprint and a chunk, the site keeps a `Weak` reference to that chunk and its body package.

From then on, a call takes the forward link first:
- it upgrades the `Weak`;
- it binds through the `CallGen` link's own binder, with the same type checks, wrapped-routine
  check and declines (`run_trir_gen_linked`);
- it runs the chunk.

It does not recompute the resolution state and does not probe the map. A shape the binder
declines, such as a junction or an argument a type check refuses, falls through to the keyed
link and then to the generic dispatch, exactly as before.

The reference is weak because forward links can close a cycle that strong `Arc`s would leak.
For example, `parse-thing` links `parse-obj` with a `CallTr` and `parse-obj` links
`parse-thing` forward. The callee chunk is owned by its `CompiledFunction`, so the upgrade
succeeds for as long as the routine exists.

### D3. Precompilation carries the proof, not the link

`TrForward` encodes only the proved fingerprint. A decoded site re-links on its first call
after loading, by D2. An inlined callee's call sites are cloned into the caller's chunk, and
they share the original site's cell. A copy made before the declaring scope closed therefore
sees the proof too.

## 3. Consequences

- The steady-state cost of a forward `my sub` call drops by the context recompute and the hash
  probe. The PR measures how much.
- A forward call's resolution is decided by Raku's lexical rule, not re-derived from
  mutsu's by-name resolution state on every call. The two can only disagree when mutsu's
  by-name resolution is wrong for a lexical sub, for example a later global routine of the same
  name shadowing a `my sub`. In that case the first call does not reach the proved routine and
  the site never links (D2), so no new divergence is introduced.
- Each `TrInnerCall` carries one `Arc` cell, which costs one allocation per call site at
  compile time.

## 4. Alternatives considered

- **Compile routines in dependency order (callees first, `CallGen` only on back edges).** This
  is O2's suggestion. It would turn many forward calls into real `CallTr`s with
  compile-time-bound arguments. However, it reorders the compile of a scope's routines, whose
  side effects (`trir_routines`, free-variable capture plans, frame-lexical proofs) depend on
  declaration order. Mutual recursion still leaves one back edge per cycle, and a back edge
  needs exactly this ADR's mechanism. Deferred; this ADR does not preclude it.
- **Fill the link at compile time.** When the scope closes, the callee's `Arc<TrChunk>` is in
  hand. The site could hold it directly and skip the first generic call. That covers in-memory
  compiles only: a precompiled module decodes bodies lazily and separately (`LazyFn`), so the
  decoded site must re-link at run time anyway. One mechanism for both paths is simpler and
  just as fast after the first call.
- **A strong `Arc` link.** It leaks every mutually recursive pair of chunks, which matters for
  code compiled repeatedly by `EVAL`.
- **Drop only parts of the state check.** For example, compare `fn_resolve_gen` only. That
  still pays the per-call probe, and it is still a check of a state the lexical proof shows to be
  irrelevant.

## 5. Open questions

- Whether a proved site should also bind through `CallTr`'s compile-time-shaped binder when the
  callee's parameters allow it. Those are parameters with no type check and no sigil, whose
  kinds match the arguments. This would remove the per-call `bind_ro_param_known`. It is left
  to a measurement after this lands.
