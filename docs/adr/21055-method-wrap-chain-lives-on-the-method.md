# ADR-21055: A method's wrap chain lives on the method

- **Status**: Accepted (M1, D1) (maintainer decision, 2026-12-11, [comment on #21061](https://github.com/tokuhirom/mutsu/pull/21061#issuecomment-7636143780))
- **Issue**: [#21055](https://github.com/tokuhirom/mutsu/issues/21055); carrier
  [#20166](https://github.com/tokuhirom/mutsu/issues/20166)
- **Relates to**: ADR-20889 (W1: a routine's wrap chain lives in its `RoutineCell`; §4 leaves
  method wraps to a follow-up), ADR-11827 (`RoutineCell`), ADR-0019 E10 (the current method wrap
  store)

## 1. Context

ADR-20889 W1 moved a sub's `.wrap` chain onto the routine's `RoutineCell`, so a call finds the
chain through the callee. Method wraps were left where they were: `Registry::method_wrap_chains`,
keyed by `(class, method name, candidate index)`, with `DISPATCHER_WRAP_IDX` for a multi method's
dispatcher. About 100 sites read or write that table (40 of them the by-name method-call paths in
`src/vm/vm_call_method_*`).

A `Method` object is an `Instance` that names its method through three attributes
(`__mutsu_lookup_class`, `__mutsu_lookup_method`, `__mutsu_lookup_candidate_idx`). It carries no
cell. Because the chain is found by that triple, not through the object, two rakudo behaviours
are missing (rakudo 2026.11 vs mutsu):

```raku
class P { method m { "p" } }
P.^lookup('m').wrap(-> |c { "W(" ~ callsame() ~ ")" });
my $meth = P.^lookup('m');
say $meth(P);                  # rakudo W(p)          mutsu p
my $c = P.^lookup('m').clone;
$c.wrap(-> |c { "C(" ~ callsame() ~ ")" });
say P.m, $c(P);                # rakudo W(p)C(W(p))   mutsu C(W(p))p
```

1. A direct call of a `Method` object skips its chain.
2. A wrap of a clone lands on the original: the clone copies the addressing attributes.

What rakudo does today, measured on 2026.11 (each line is one probe):

| Probe | rakudo |
| --- | --- |
| `A.^lookup('m').wrap` for `class A does R`, `class B does R` (non-parametric role) | `A.m` wrapped, `B.m` not; `A.^lookup('m') === B.^lookup('m')` is `False` |
| the same with a parametric role `R[1]` composed by two classes | only the looked-up class |
| `P.^lookup('m').wrap`, then `Q.m` for `class Q is P` | wrapped (inheritance finds `P`'s object) |
| `M.^lookup('f').candidates[0].wrap` of a multi method, no dispatcher wrap | `C(i)` |
| dispatcher wrapped, candidate wrapped later, **no call in between** | `D(C(i))` |
| dispatcher wrapped, **called**, then a candidate wrapped | `D(i)`: the candidate wrap is never seen |

The last row is the one divergence question this ADR raises (§3.2).

## 2. Options

### M1. Every method declaration owns a `RoutineCell`; the chain lives there (W1 for methods)

- `MethodDef` gains `cell: RoutineCell`, made when the class composes the method (composing a
  role's method into a class makes a new cell per class, so the first two probes above keep their
  answers).
- Every `Method` object built from a def carries that cell: `.^lookup`, `.^find_method`,
  `.^methods`, `.^method_table`, `.candidates`, accessor methods. It keeps the
  `__mutsu_lookup_*` attributes for introspection, not for wrapping.
- `.wrap` / `WrapHandle.restore` on a `Method` object edit its cell. `Mu.clone` forks the cell
  (`RoutineCell::forked`), copying the chain the original had at that moment, as W1 does for subs.
- A direct call of a `Method` object runs its cell's chain.
- The by-name method-call paths read the resolved def's cell instead of the triple. The
  process-wide "a wrap was ever made" flag of ADR-0110 §3.3 stays the fast-path guard, so a
  program that wraps no method pays one load per call, as today.
- The two chains with no `MethodDef` get a cell of their own, held per `(class, family)` in the
  class's type entry: a multi method's dispatcher (today `DISPATCHER_WRAP_IDX`) and a built-in
  class's method (`IO::Handle.print`, `builtin_method_wrap.rs`).
- `Registry::method_wrap_chains`, `method_wrap_owners`, `dispatcher_wrapped_methods` and
  `candidate_wrapped_methods` go away.

For:

- One model for subs and methods. Both repros follow from it, with no special case.
- The triple can collide or go stale (a re-composed class, an `augment` that re-indexes a
  multi's candidates); a cell cannot.
- It removes a global table from the method-call path, as W1 did for subs.

Against:

- Every path that builds a `Method` object must hand on the cell. A missed one silently drops
  wraps, as in W1. The `.candidates` path for subs already shows this kind of bug (#21058).
- `augment` and `^add_method` after composition must make a new cell for a new def and keep the
  old cell for an unchanged one.
- Large: roughly 100 sites, in about 35 files.

### M2. Keep the triple table, make the `Method` object carry its own key

Mint an id per `Method` object. A clone gets a new id, and the table is keyed by that id instead
of the triple. A direct call looks the id up.

For:

- Smaller: the table and its readers stay.

Against:

- Two wrap models (cells for subs, an id table for methods) keep two sets of lookup paths.
- The by-name call has no `Method` object, so it still needs the triple to find "the" object's
  id. That is the name-keyed guess W1 removed for subs.

### M3. Leave it

Document the two repros as known gaps.

Against: both repros are plain rakudo behaviour, and ADR-20889 already decided the model.

## 3. Recommendation

**M1.** It is ADR-20889 W1 applied to methods, which that ADR already anticipated ("methods
already have a `RoutinePrototype` with a cell, so a later slice can move them onto it").

### 3.1 Slices

1. `MethodDef::cell`, made at composition (one per class for a role's method). `Method` objects
   from `.^lookup` / `.^find_method` carry it; `.wrap`, `.restore`, `Mu.clone` and a direct
   call use it. The by-name call path reads the def's cell. This slice makes both repros pass.
2. `.^methods`, `.^method_table`, `.candidates`, accessors, `augment`, `^add_method`.
3. The multi dispatcher's cell and the built-in class's per-class cell. Then delete
   `method_wrap_chains` and its satellites.

### 3.2 Divergence question for the maintainer

rakudo does not run a multi method candidate's wrap when the wrapped dispatcher was already
called before the candidate was wrapped:

```raku
class M { multi method f(Int) { "i" }; multi method f(Str) { "s" } }
M.^lookup('f').wrap(-> |c { "D(" ~ callsame() ~ ")" });
say M.f(1);                                                   # D(i)
M.^lookup('f').candidates[0].wrap(-> |c { "C(" ~ callsame() ~ ")" });
say M.f(1);                                                   # rakudo D(i), mutsu today D(C(i))
```

The same program without the first `say` prints `D(C(i))` on rakudo, and a candidate wrap
without a dispatcher wrap is seen after earlier calls (`i`, then `C(i)`). So the result depends
on whether the wrapped dispatcher has already run: it looks like a dispatch-cache artefact, not
a language rule. The same happens for a `multi sub` (`&g.wrap`, call, `&g.candidates[0].wrap`).

- **D1 (recommended): do not copy it.** A wrap always takes effect on the next call. mutsu
  already prints `D(C(i))` for the method form; M1 keeps that, and the sub form follows once
  #21058 is fixed. Record it in `docs/rakudo-divergences.md`.
- **D2: copy it.** A wrapped dispatcher snapshots its candidates' chains at its first call.

Whether to diverge is the maintainer's call (AGENTS.md).

## 4. Consequences

- A wrap changes one method object, as on rakudo. A clone is a different object, and a direct
  call of a `Method` object runs its wraps.
- Code that builds a `Method` object must carry the def's cell. A path that does not loses wraps,
  the same class of bug W1 created for subs.
- `Registry::method_wrap_chains` and its three satellite sets are retired. `WrapTables` and the
  registry no longer hold any wrap chain.
