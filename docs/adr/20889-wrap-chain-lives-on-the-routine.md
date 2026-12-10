# ADR-20889: A routine's wrap chain lives on the routine

- **Status**: Accepted (W1) (maintainer decision, 2026-12-10, [comment on #20905](https://github.com/tokuhirom/mutsu/pull/20905#issuecomment-7602802935))
- **Issue**: [#20889](https://github.com/tokuhirom/mutsu/issues/20889); carrier
  [#20166](https://github.com/tokuhirom/mutsu/issues/20166)
- **Relates to**: ADR-20879 (R1, the site-keyed static prototype), ADR-11827 (a routine has
  identity; `RoutineCell`), ADR-0110 §3.3 (the "any routine wrapped" guard of linked calls)

## 1. Context

ADR-20879 R1 gave a scope routine that a parse-time `BEGIN` changed a static prototype keyed by
its declaration site. That covers the parse-time side only. A wrap the **run** makes still goes
into the name-keyed tables of `DispatchState::wraps` (`WrapTables`):

- `chains`: sub id → the stack of (handle id, wrapper);
- `sub_names` / `sub_packages`: sub id → bare name and package;
- `name_to_sub`: bare name → the `Sub` value `.wrap` was first called on;
- `callable_ids`: bare name → the registration's callable id at the first wrap, which
  `routine_wrap_key` (`src/runtime/code_do_attr.rs`) compares to tell a redefinition from a
  re-wrap. When either id is unknown, it "assumes same".

A named call asks `wrapped_sub_for_call(name)`, which finds the chain through the name and then
guesses whether the routine under that name is the callee (`wrapped_sub_is_the_callee`: package
comparisons, a probe of `&name` in the env, multi lookups, a core-routine exception for #16010).

The model is wrong whenever two routines share a name, or one declaration has several clones:

```raku
sub plain-wp { sub wp { 'x' }; wp() }
sub wrapped-wp { sub wp { 'y' }; &wp.wrap(-> |c { 'W' ~ callsame() }); wp() }
say plain-wp(), wrapped-wp(), plain-wp();   # rakudo: xWyx    mutsu: xWyWy

sub outer($n) {
    sub inner { "i$n" }
    &inner.wrap(-> |c { '<' ~ callsame() ~ '>' }) if $n == 1;
    inner()
}
say outer(1), outer(2);                     # rakudo: <i1>i2  mutsu: <i1><i1>
```

In rakudo a wrap changes one code object: each entry of a scope makes a closure clone of the
routine, and a run-time wrap stays on that clone. mutsu keeps the first wrapped `Sub` under the
name, so the second `plain-wp()` runs `wrapped-wp`'s `wp`, and `outer(2)` runs `outer(1)`'s clone
(with its `$n`).

The pieces for identity already exist. Each registration of a declaration builds a
`FunctionDef` with its own `RoutineCell` (ADR-11827), and every `SubData` built from it
(`sub_value_from_function_def`, each `&name` mention) shares that cell. The cell already holds
per-routine state that every alias must see: the `does` composition, a rename, the bound
signature, `add_dispatchee`'s candidates on a captured dispatcher. A top-level routine registers
once, so it has one cell for the program; a nested routine gets a fresh one per entry of its
scope — exactly rakudo's clone granularity.

The question: where does a run-time wrap chain live, and how does dispatch find it?

## 2. Options

### W1. The chain lives in the routine's `RoutineCell`

`RoutineCell` gains the wrap chain (`RwLock<Vec<(u64, Value)>>` plus a `has_wrappers` flag, like
`dispatchees` / `has_dispatchees`). `.wrap` pushes onto the cell of the routine it is called on;
`WrapHandle` carries the cell (a `Value` of the wrapped routine, or the cell itself) instead of a
sub id, and `.restore` removes its handle from that cell.

Dispatch finds the chain through the callee, never through the name:

- a named call resolves its `FunctionDef` as it does today and asks the def's cell;
- a call of a code value (`$f()`, `&wp()`, a sink call, a lexical import chain) asks the value's
  `SubData::routine_cell`;
- `callwith` / `callsame` / `nextsame` walk the chain they were started from, as today.

The ADR-0110 §3.3 guard stays one load: a process-wide "a wrap was ever made" flag (set once,
never cleared, as `ANY_COMPOSED` is for compositions), so a program that wraps nothing pays the
same as today.

ADR-20879's prototype becomes the static half of the same model: a registration that starts from
a site's prototype copies the prototype's chain into the new cell (instead of re-noting it under
the name), and a later run-time wrap of that clone extends only that cell.

What goes away: `name_to_sub`, `sub_names`, `sub_packages`, `callable_ids`, `routine_wrap_key`'s
"assume same" guess, `wrapped_sub_is_the_callee` and its package and core-name heuristics, and the
qualified-name scan of `wrapped_sub_for_call`.

For:

- It is rakudo's model: the wrap is on the object, and a clone made per scope entry is a different
  object. Both repros above follow from it with no special case.
- It is sound by construction: there is no name to collide on, so no heuristic has to be
  complete. Every heuristic listed above exists only because the chain is found by name.
- It extends a mechanism that exists (the cell already carries `does`, rename, dispatchees) rather
  than adding a parallel one, and it removes a global mutable table from the dispatch path.
- Threads: the cell is already an `Arc` behind locks, shared across Raku threads; the chain's
  lock is per routine instead of one lock for the whole program.

Against:

- Every path that builds a code value for a routine must hand on the registration's cell. Most
  do (`sub_value_from_function_def` copies it). A path that builds a fresh `SubData` with a
  default cell for an existing routine would silently drop the wrap; today the name lookup hides
  such paths. They have to be found and fixed (each is also a latent `does`/rename bug).
- A `Mu.clone` of a routine is a distinct code object (#15897). rakudo's clone keeps the wrap it
  had at the time of the clone (the wrapper is part of the object). With W1 the clone's cell is
  forked (`RoutineCell::forked`) and must copy the chain at fork time.
- The cell's values are strong references, as its `dispatchees` already are. A wrapper closing
  over its own routine is a cycle the collector does not see through the cell. The name-keyed
  table is a GC root today, so nothing is freed there either; the leak is no worse, but it is not
  fixed.
- Method wraps (`Registry::method_wrap_chains`, keyed by class, method and candidate index) are a
  second store with the same shape. W1 does not need to move them; methods already have a
  `RoutinePrototype` with a cell, so a later slice can move them onto it.

### W2. Keep a side table, keyed by the routine's identity instead of its name

`WrapTables` keeps one map, cell identity (the `Arc` address or an id minted into the cell) →
chain. Dispatch asks the map with the callee's cell id.

For:

- `RoutineCell` stays as it is; the table stays the one place that holds wrappers (one lock, one
  GC root).
- It removes the name heuristics, like W1.

Against:

- It is W1 with an extra indirection and a lookup per call of a wrapped program.
- Entries outlive their routine: a nested routine wrapped on each entry of its scope adds one
  entry per entry, and nothing removes it when the clone dies, unless the key is a weak reference
  that the table sweeps. W1 frees the chain with the cell.
- The table lock is shared by every thread's wraps and calls.

### W3. Keep the name-keyed table, mint a callable id per registration

`routine_wrap_key` already compares the registration's callable id. Make every registration of a
nested routine mint a fresh, visible callable id, and drop the "assume same" fallback, so a
redefinition or a new clone starts a new chain.

For:

- Smallest change.

Against:

- It fixes the second repro only. The first repro has two different declarations with one name in
  two scopes; telling them apart by name still needs the package/env heuristics, which are the
  source of the bug class (#11350, #16010 and this issue are all the same shape).
- It keeps the global name table and the guess, which ADR-20879 already called debt.

## 3. Recommendation

**W1.** It is the only option where "which wrap chain does this call run" has a structural
answer (the callee's own cell) instead of a guess from the name, and it reuses the identity
ADR-11827 introduced for the same reason. W2 has the same semantics with a worse lifetime story;
W3 leaves the bug class in place.

Implementation order:

1. `RoutineCell` gains the chain and the process-wide "a wrap was made" flag. `.wrap` /
   `WrapHandle.restore` write the cell; `Mu.clone` / `forked` copy it.
2. Dispatch reads the callee's cell: the named-call path (`wrapped_sub_for_call` callers), the
   code-value call paths (`resolution_call_sub.rs`, the VM's sink and lexical-import calls), the
   TRIR linked-call guard (ADR-0110 §3.3) and `wrapped_bound_routine`.
3. ADR-20879's `ScopeRoutinePrototype::wrappers` is copied into the registering clone's cell
   (`adopt_scope_routine_prototype`), replacing its re-note under the name.
4. Remove `name_to_sub`, `sub_names`, `sub_packages`, `callable_ids`, `routine_wrap_key` and
   `wrapped_sub_is_the_callee`. Fix every path the removal exposes that builds a routine's code
   value without its registration cell.
5. Tests: both repros of #20889, a closure clone of a wrapped scope routine, `.restore` through a
   handle kept past the scope, a wrapped routine called from another thread, and the existing
   wrap tests (`t/routines/*wrap*`, the `S06-advanced/wrap*.t` roast files) unchanged.

## 4. Consequences

- A wrap changes one routine object, as on rakudo: same-named routines of other scopes, and other
  clones of the same declaration, are not wrapped.
- The name-keyed wrap tables and their package/env heuristics are retired; `WrapTables` keeps
  only ADR-20879's site prototypes.
- Code that builds a routine's code value must carry the registration's `RoutineCell`; a path
  that does not loses `does`, rename and wraps alike, which makes such bugs one bug.
- Method-candidate wraps stay in `Registry::method_wrap_chains` until a follow-up moves them onto
  the method's `RoutinePrototype` cell.
