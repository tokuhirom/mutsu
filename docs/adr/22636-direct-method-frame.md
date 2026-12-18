# ADR-22636: A planned method frame runs on its caller's env when its body names nothing the frame owns

- **Status**: Accepted (2026-12-18)
- Date: 2026-12-18
- Issue: [#22636](https://github.com/tokuhirom/mutsu/issues/22636), for the floor of
  [#18267](https://github.com/tokuhirom/mutsu/issues/18267) (O2: method `$o.m` ≤ 3k Ir per call)
- Follows: [ADR-18393](18393-slot-frame-without-env-overlay.md) Amendment A1 §8.3 item 4, which
  leaves lifting the slot frame's `NAME_VIEW` / `ROUTINE_STATE` exclusions to "their own ADR,
  starting from §8.1's table" once a workload makes them worth it. This is that ADR; the workload
  is Anton's application benchmarks ([#21074](https://github.com/tokuhirom/mutsu/issues/21074)).
- Related: [ADR-14633](14633-call-frame-materializes-no-name-keyed-env.md) (fixtures),
  [ADR-12529](12529-frames-resolve-names-through-the-static-link.md) (the static link),
  [ADR-19638](19638-per-name-foreign-binding-latch.md) (`FOREIGN_BINDING`),
  [ADR-22584](22584-a-written-type-constraint-is-resolved-once-per-site.md) (type names resolved once per site),
  [ADR-15737](15737-raku-level-call-path-footprint.md) D1 (per-site plans).

## Decision question

Should a planned method call whose body reads no name the frame itself owns run on its caller's
`Env` handle, with no overlay, readonly scope or fat record, the way ADR-18393's slot frame
already does for leaf bodies? Its body may call subs and methods, name types and declare plain
`my` scalars. The type and sub names it reads are resolved once by an ordinary lean call and
replayed under guards that make the replay exact.

## 1. Context

### 1.1 Where the methods of the Anton benchmarks run

Measured with an env-gated per-tier counter (not committed) on main `617a2f16`. The workloads are
Graph's a-star on a 40×40 grid (Grid-graph) and `trie-create` over 2,000 words (Trie-creation).

| method (calls) | frame | why not a cheaper frame |
| --- | --- | --- |
| `HeapNode::TWEAK` (14,147) | lean | |
| `LeftistHeap!merge-nodes` (12,533 + 3,149) | lean + fast | `HeapNode` type-object argument |
| `LeftistHeap!has-priority` (12,533) | lean | |
| `LeftistHeap!make-node` (12,534) | fast | `--> HeapNode:D` (lean since #22634) |
| `LeftistHeap!normalize-comparator` (12,534) | fast | closures in the body (lean since #22637) |
| `LeftistHeap.push` / `.insert` (1,613 each) | fast | multi; `--> LeftistHeap:D` |
| `Trie.merge` (7,302) | fast | multi winner, `Bool :$merge-clones = True` |
| `Trie.setValue` / `.setKey` (7,298 / 7,247) | lean | |
| `Trie.setChildren` (7,248) | fast | |

No hot method reaches the method kernel, and only one reaches the slot frame: their bodies call
subs, name types, declare `my` scalars and pass locals to calls. These are exactly the slot
frame's `NAME_VIEW` and `DECL_NAMES` exclusions. A typical body (`!make-node`) compiles to:

```
SetVarDynamic { name: "r", dynamic: false, local_slot: Some(7) }   # my $r
GetLocal / JumpIfFalse / CallMethodMut(.v on a param slot) / SetLocalDecl
GetBareWord("HeapNode")                                           # a type word
CallFunc("max", arg_sources)                                       # a sub by name
WrapVarRef(slot 7) / MakeNamedArg / CallMethodMut(.new on "HeapNode")
```

On Grid-graph (40×40), module load is 2.49G Ir of the 6.39G run. Of the remaining ~3.9G a-star
work, ~73k method calls at ~10k Ir of frame each are ~0.73G, about 30%.

### 1.2 What a lean call costs today

Measured on main `617a2f16` (profiling build, callgrind slope N = 2000 → 6000) for
`method lnil($a --> Nil) { return if $a; 1 }`, called on an instance in a loop. The whole call is
9,301 Ir from the call-site op.

| layer | Ir |
| --- | ---: |
| call-site op → site inline cache → plan pick (`exec_call_method_mut_site`, `try_method_site_ic`, `run_method_site_ic_plan`: argument type keys 353, source decode, IC entry) | ~1,650 |
| plan replay → frame entry (`replay_method_call_plan`, `run_planned_method_frame`: dispatch frame 111, samewith pop 62, kernel probe, `lean_args_ok`) | ~600 |
| the lean frame, excluding the body | 6,169 |
| the body (`run_compiled_method_body`) | 631 |

Inside the frame (inclusive, Ir per call):

| item | Ir |
| --- | ---: |
| frame-local work inlined into `call_compiled_method_lean_in_unit` | 1,310 |
| `pop_call_frame` (locals drop 329, `replay_readonly_undo` 155, record copies) | 766 |
| return finalize: `finalize_method_result_fast` 441 + `method_return_fast` 402 (two string-hash lookups; fixed by #22634) | 843 |
| `push_call_frame` | 316 |
| `insert_fast_param_values_by_name` | 307 |
| `mark_fast_method_params_readonly` + unmark | 351 |
| `pop_routine` + `push_method_routine_with_location` | 364 |
| `Env` overlay: `scoped_child` 161, clone 92, two drops 178 | 431 |
| attribute cells and guards, `Symbol::intern`, result sharing, the rest | ~1,000 |

The general fast binder costs 13–17k for the same body. ADR-18393 A1 §8.1 has its breakdown.

The slot frame does not deliver its D4 target either. `method lnd($a, :$z = 3) { $a + $z }`
runs in the slot frame at 10.8k per call: the frame itself is 4.3k inclusive, of which the body
is 842, and the site layers are 3.4k.

### 1.3 Why widening admission alone stops short

#22634 and the closures slice move fast-binder calls onto the lean frame, ~4–5k each. The lean
frame's own ~6.2k then remains, and its biggest items are not on any single path. They are the
frame contract that ADR-18393 §1.3 describes: an overlay, a readonly scope and a fat record.
Shaving it in place (stage 1 below) reaches about 6–7k per call. The 3k target needs a frame
without the contract for bodies like §1.1's.

### 1.4 What the overlay holds, and who reads it

The lean frame's overlay is `Env::scoped_child(caller env)`, marked as a frame root. Into it the
frame writes:

- the parameters, by name (only those `fast_param_env_mask` keeps);
- the method's capture (`install_method_capture_fast`, for a method with a captured scope);
- the owner's class-body statics (`inject_class_body_statics`);
- the callable id (only for a body with closures, or a frame that merges);
- the frame-root marks (`mark_owns_routine_state`, and `mark_outer_is_unit` for a method
  declared at program scope);
- whatever the body declares into env (`SetVarDynamic`, env-backed `my`).

A by-name lookup that misses the overlay continues into the caller's env, the same chain the
caller itself sees. The frame-root marks change a lookup only for:

- the routine state: `$_`, `$/` and `$!`;
- names the static link handles (`env::static_link`): plain user lexicals and bare type-shaped
  names, for a frame linked to its unit.

So for a body that:

- (a) reads no name in that set by name;
- (b) reads by name no name of the frame-owned set F (parameters, `self` and the fixtures, the
  owner's class-body statics, the capture's names, the body's own locals and declarations);
- (c) writes nothing by name into its frame;

the overlay changes nothing the body can observe. The frame's callees build their own overlays,
with the caller's env as the parent either way. Their dynamic lookups (`$*x`) walk the same chain
minus a tier that holds no dynamic.

Two problems remain, and stages 2 and 3 solve them:

- Type words and sub names are exactly the "bare type-shaped" and lexically scoped names of (a).
- `my` writes a name (c).

## 2. Decision

**A *direct frame* is the slot frame of ADR-18393 D1 with a wider admission.** It is a slot
window, the slim record and the routine frame with its fixtures. It has no overlay, no readonly
scope and no saved side registers, and it runs on the caller's `Env` handle. It runs a per-plan
*direct body*: a copy of the method's code in which the name reads that need the frame root are
replaced by answers resolved once (D3). Admission is decided from the code and the plan, never
by a whole-program analysis.

### D1. Frame needs v2: an exhaustive op classification

`CompiledCode` gets `frame_needs_v2`, computed once by a `match` over `OpCode` with no wildcard
arm. A new op therefore fails to compile until it is classified. Each op is one of:

| class | examples | direct frame |
| --- | --- | --- |
| `Pure` | constants, arithmetic, comparisons, jumps, `Dup`/`Pop`, `Itemize`, `DerefContainer`, `GetLocal`/`SetLocal` of a non-parameter slot, attribute reads and writes through the instance cell, `CallMethod` on a value, `MakeNamedArg`, `ContainerizePair`, `Return` | admitted |
| `NameRead(n)` | `GetBareWord(n)`, `GetGlobal(n)`, the name operand of `CallFunc(n)`, a `CallMethodMut` whose receiver is the bare word `n` | admitted per D2/D3 |
| `SlotDecl(s)` | `SetVarDynamic { dynamic: false, local_slot: Some(s) }` where `env_free_decl_slot` holds statically, with `SetLocalDecl` | admitted per D4 |
| `ParamArg(p)` | a parameter slot that reaches a call as an argument (`WrapVarRef`, `arg_sources` naming it) | admitted per D5 |
| `ParamWrite(p)` | a write or bind to a parameter slot | refused |
| `NameWrite` | `SetGlobal`, a by-name rebind or write-back to a non-slot name | refused |
| `Closure` | closure creation | refused (ADR-18393 stage 3 issue) |
| `RoutineState` | reads or writes of `$_`, `$/`, `$!` | refused |
| `Dispatch` | `callsame`, `nextsame`, `samewith`, `callwith`, `nextwith`; a capture; an observed `*%_` | refused |
| `Reflective` | `EVAL`, `::()`, `MY::`/`OUTER::`/`CALLER::`, `callframe`, `static_name_lookup`, `needs_reflective_capture` | refused |
| `Phaser` | phasers, `let`/`temp` | refused |

The existing slot frame list becomes the `Pure` subset. The slot frame is the direct frame of a
body that has only `Pure` ops.

### D2. Names the frame owns are never read by name

At plan install, F is known:

- the parameters (`param_storage_names`);
- the fixtures (`self`, `?CLASS`, `?ROLE`, `__ANON_STATE#`);
- the body's locals (`cc.locals`, `env_only_decls`);
- the owner's class-body statics (`class_body_static_names`, fixed once the class is composed);
- the capture's keys.

A method with a capture (`def.has_capture()`) is refused in this ADR: a capture's key set can
grow after composition.

A plan is direct only if no `NameRead(n)` has `n ∈ F`. A `NameRead(n)` of a name outside F
resolves through the same chain with or without the overlay (§1.4). The exception is a name the
static link treats specially, which D3 handles.

### D3. Type words and sub names are resolved once and replayed under guards

For a method whose code links to its unit (`links_frame_to_unit`), a `NameRead(n)` that the
static link may answer (`static_link::lexically_scoped(n)`, or a bare type-shaped word) is
admitted only through a replayed answer:

- **Record.** The first calls run in the lean frame, which has the frame root and so resolves
  exactly. For each such site, the plan records the answer: the type object for `GetBareWord`,
  the resolved routine for `CallFunc`.
- **Rewrite.** The direct body replaces the op with a load of that answer: `LoadConst` of the
  type object, and a new `CallResolved { routine_idx, arity, arg_sources_idx }` for the sub.
- **Guard.** The guard is checked once at frame entry, for the plan. Each part is O(1):
  - the registry declaration generation is the one recorded, so no type, sub or `augment` was
    declared since;
  - `!may_have_lexical_storage(n)` (the `LEXICAL_STORAGE_HEAD` latch, #22624) holds for every
    replayed `n`, so no `my class n` or other lexical storage of `n` was ever created anywhere;
  - `!may_bind_foreign(n)` (`FOREIGN_BINDING`, ADR-19638) holds for every replayed `n`, so no
    `::n` / `&n` was ever rebound foreign;
  - the routine tables' generation is the recorded one, for `CallFunc`.

  A failed guard runs the call in the lean frame. The plan re-records on the next install.
- **No caller shadowing.** With both latches clear, no frame anywhere holds a lexical `n`. The
  answer the lean frame resolved is therefore the answer for every caller. A caller with
  `my class HeapNode` sets the latch, and every direct plan that replays `HeapNode` refuses from
  then on.

A `NameRead(n)` that is neither in F nor static-link-sensitive (an `our` variable, a package
global, a dynamic `$*x`) is executed as is. It reads the same chain as under the lean frame.

### D4. A plain `my` is its slot

A `SlotDecl(s)` in a direct body is rewritten to its `SetLocalDecl` alone: the `SetVarDynamic`
and the readonly unmark are dropped. This is sound for three reasons:

- no op of the body reads the name by name (D2: locals are in F);
- a non-dynamic `my` is invisible to callees, so no callee could find the name either;
- `env_free_decl_slot` already guarantees the slot is the variable's only home.

A typed `my` keeps its ADR-22584 type site: its check reads the slot's declared constraint, not
the env.

### D5. Readonly is kept only where it is observable

A parameter is readonly, and that can be observed in three ways:

- a write to it: `ParamWrite`, refused by D1;
- an `is rw` / `is raw` bind of it in a callee;
- `CALLER::` from a callee: not possible, since parameters are not dynamic.

Only a `ParamArg(p)` can reach a callee's binder, so the direct frame marks exactly the
`ParamArg` parameters readonly, through the existing name-keyed set, and undoes those marks on
exit. A parameter that is only read gets no mark. This keeps today's refusal message and path
for `is rw` binds.

### D6. Frame shape and exit

The direct frame consists of:

- the slot window;
- ADR-18393 D1's slim record, tagged `kind: Direct`;
- the routine frame with its fixtures.

Its exit truncates the value stack, pops the routine frame and the record, and restores the
locals base. The result goes through D7.

`CALLER::`, `callframe` and panic recovery read the record, as for slot frames (ADR-18393 D3).

**Debug invariant.** At exit the env handle is pointer-equal to the one at entry, and nothing
was inserted into the caller's tier during the frame. A violation is a missing D1 class: the fix
is to add the class, never to write the env.

### D7. Per-call facts move into the plan

These are computed at plan install, for every planned frame (lean and direct):

- **Return fact.** One of: none; definite (`Nil`, `True`, `False`, `Empty`); fast core type
  `(kind, sym)`; user class (`Node`, `Node:D`); or general. The finalize matches on the fact,
  with no string probe.
- **Arguments.** A plan whose parameters cannot alias (no container parameters) skips
  `decode_arg_sources_shared` and the pending-source bookkeeping. A lean or direct frame
  discards them anyway.
- **Kernel probe.** A plan with no kernel skips the kernel probe.
- **Dispatch frames.** A plan whose code has no `Dispatch` class pushes no samewith or dispatch
  context frame. ADR-18393 §1.5 measured these at ~0.6k per call.

### D8. Switch and safety net

- `MUTSU_DIRECT_FRAME=off` disables D1–D6. Planned calls then take the lean frame, as today.
  The switch is part of `compile_inputs::environment_fingerprint` only if a compile-time
  artifact depends on it (the direct body is built at plan install, at run time, so it should
  not).
- Parity runs: `t/`, the roast whitelist, and the ADR-18393 §4 dist set (CSS::Properties, Red,
  AttrX::Mooish, Monad, MCP::Server::Tool::Web) plus Graph and ML::TriesWithFrequencies, with
  the switch on and off.

## 3. Targets (Ir per call, `scripts/call-path-ab.sh` plus §1.1's micro shapes)

| shape | today | after stage 1 | after stage 3 |
| --- | ---: | ---: | ---: |
| `$o.m0` (constant body) | ~9k | ≤ 7k | ≤ 3k |
| `!make-node` shape (type word, sub call, `my`, `--> C:D`) | ~12k (fast: 17k) | ≤ 9k | ≤ 4.5k |
| site layers | ~2.2k | ≤ 1.2k | ≤ 0.8k |
| frame, excluding the body | ~6.2k | ≤ 4.5k | ≤ 1.5k |

**Workloads.**

- Grid-graph a-star (40×40): ~73k planned method calls × ~6k saved ≈ −0.44G of ~3.9G work
  (≈ −11% of the run past module load).
- Trie-creation: ~36k calls ≈ −0.2G (≈ −4% of the 2,000-word run).

Each stage re-measures.

**Stop rule.** This is #18267's rule: a stage whose measured saving is under a third of its
estimate stops, and the reason is written down before the next stage.

## 4. Stages

1. **In place (no new frame; under ADR-18393 A1 §8.3.3).**
   - D7's plan facts.
   - D5's readonly mask on the lean frame too: parameters that are only read get no mark.
   - The `Symbol::intern` and arg-type-key costs on the site path.
   - The first piece (return spec interned once) is #22634.
2. **Classification and direct bodies.**
   - D1, and the D2 check.
   - The D3 record, rewrite and guard, including `CallResolved`.
   - D4.
   - The direct frame entered from the plan for bodies whose ops are `Pure`, `NameRead`
     (replayed or chain-identical), `SlotDecl` and `ParamArg`.
3. **The slim frame for the slot and direct frames.**
   - Drop the `Env` clone and the side-register record (ADR-18393 D1, prototype `2`).
   - A light routine-frame push.
   - The slot window filled from the plan.
4. **Later, separate issues.**
   - Closures: ADR-18393 stage 3, cell capture.
   - Frame-owned `$_`/`$/` (`RoutineState`).
   - Methods with a capture.

## 5. Risks

| risk | handling |
| --- | --- |
| A name the static link would hide is read through the caller's chain | D3 admits a static-link-sensitive name only as a replayed answer under the two latches. Otherwise the plan is refused. |
| A replayed type or sub goes stale (`augment`, a late `sub`, `EVAL` declaring a type) | The registry and routine-table generations in the guard. The latches are monotonic, so a once-shadowed name never replays again. |
| An op class is wrong | The exhaustive `match` (a new op cannot be forgotten), D6's debug invariant, the parity runs, and the kill switch. |
| `is rw` / `is raw` callee binding a parameter | D5 keeps the marks exactly for `ParamArg` parameters. |
| A dynamic variable declared by the body | A `dynamic: true` `SetVarDynamic` is not `SlotDecl`. It is refused. |
| `return` inside the body | The routine frame and callable id stay, as in the slot frame. |
| Roles, mixins, multis | Inherited from the lean gate: a role owner or one with role bindings is refused. A multi winner is a plan like any other once chosen. |
| Threads | The plan and the direct body are immutable `Arc`s built at install. The latches are atomics. There is no new shared mutable state. |

## 6. Alternatives

- **Keep shaving the lean frame in place only (stage 1).** It reaches about 6–7k per call,
  because the overlay, readonly scope and fat record stay. That is not the 3k target.
- **Widen the slot frame's closed list without D3.** ADR-18393 A1 §8.1 measured this: it admits
  0–2% of the fast-binder calls of the dists it looked at, because every real body names a type
  or a sub.
- **A cached per-method overlay** (`scoped_child` built once). ADR-18393 §6 rejected it: the
  parent must be the caller for callees' dynamic lookups.
- **Inline small methods into callers, or JIT the call** (rakudo's and rakupp's route). This
  could go further, but it needs deopt (ADR-19315) for every assumption D3 guards. The direct
  frame is the interpreter-level floor such a JIT would enter anyway.

## 7. Open questions

- Whether `CallResolved` should reuse the positional-light sub call (the #22600 thread's area)
  or a new op. Stage 2 decides with the #22600 thread.
- Whether the direct body's attribute reads should read the layout slot directly, as the
  kernel's `AccessorRead` does. Stage 3 measures it.
