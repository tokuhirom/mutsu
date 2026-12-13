# ADR-12875: Method-object and deferred calls replay the method call plan; a wrapped method only if still needed

- **Status**: Accepted (maintainer approved, 2026-12-14 JST; proposed 2026-12-14)
- **Issue**: [#12875](https://github.com/tokuhirom/mutsu/issues/12875) (Method::Protected's
  wrapped method is ~10x slower than an inline lock; `t/01-basic` 34 s locally vs 3 s on rakudo)
- **Related**:
  - [ADR-15737](15737-raku-level-call-path-footprint.md) D1 and
    [ADR-18244](18244-wide-raku-code-floor-staged-structural-plan.md) O2: the method call plan
    (`vm_method_call_plan`). This ADR extends who may replay a plan; it adds no new cache.
  - [ADR-21055](21055-method-wrap-chain-lives-on-the-method.md): a method's wrap chain lives on
    its declaration's `RoutineCell`. That is what makes a plan able to name the chain it replays.
  - [ADR-18393](18393-slot-frame-without-env-overlay.md) and its Amendment A1: the frames (slot,
    lean, fast binder). Unchanged here; a replayed plan enters whichever frame the plan chose.
  - [ADR-21132](21132-method-rows-end-state.md): built-in method rows. Out of scope: this ADR
    touches only user methods and user wrappers.
  - [ADR-0019](0019-compiled-declarations-and-unified-method-dispatch.md) E9: the deferral frame (`method_dispatch_stack`,
    `DeferralEntry`).

## 1. Context

### 1.1 What a call costs, by shape

Release build of `main` @ `7d947553`, callgrind, the slope between N = 200 and N = 2,200
iterations of the loop (so start-up and JIT compilation cancel out):

| case | Ir per call |
| --- | ---: |
| `$o.m` (`method m() { 1 }`, a planned JIT site) | 1,703 |
| `$o.m(1)` (`method m($x) { $x }`, lean frame) | 9,603 |
| `my &f = C.^find_method('m'); f($o)` (Method-object call) | 33,672 |
| `$o.m` with `m` wrapped by `my method (\|c) { callsame }` | 64,918 |
| the same wrapped by Method::Protected's `my &o = nextcallee; o(self, \|c)` | ~110,000 |

A wrapped call is 38x a plain one, and a Method-object call 20x. Method::Protected wraps every
`is protected` method, so each of its calls pays the wrapped figure plus the lock.

### 1.2 Why: neither shape ever reaches a plan

The plain call is cheap because its site replays a `MethodCallPlan`: resolution, the gate and the
frame decision were made once per (receiver class, method, argument type keys) and registry
generation. Two shapes never get there:

- **A wrapped method.** The early lanes and the plan lookup skip any method name for which
  `method_name_ever_wrapped` holds. The call takes the by-name tail
  (`compiled_mut_resolved_dispatch` -> `check_method_wrap_chain`) every time.
- **A Method object.** `call_method_object_instance` re-resolves through
  `dispatch_qualified_call` and runs `run_resolved_method_compiled_or_treewalk`, which is not keyed
  on any site and so has no plan to replay.

Per-call breakdown of the wrapped `callsame` case (64.9k):

| piece | Ir per call |
| --- | ---: |
| the wrapper's `\|c` bound by the general closure binder (`bind_function_args_values_inner`) | ~10,900 |
| the inner method, entered through `call_compiled_method`'s full gate instead of a planned frame | ~9,700 (a planned lean frame: ~2,000) |
| the wrapper closure frame itself (`call_compiled_closure_in_unit`, overlay, caller env) | ~8,000 |
| `push_wrapped_method_dispatch_frame` / `build_method_dispatch_frame` (re-resolved per call) | ~4,200 |
| `DeferralEntry` and `MethodDef` clones (two `Box<MethodDef>` deep clones and drops per call; the clone's `frame_plan` `OnceLock` is cold, so the plan is rebuilt per call) | ~4,700 |
| the built-in wrap-chain probe, twice (removed by PR for #12875, ~3.8k) | ~5,800 |
| the rest: `callsame` bare-word lookup, `dispatch_next_candidate`, symbol interning | ~20,000 |

The Method-object call (33.7k): `call_method_object_instance` ~5k (six `AttrMap` string lookups,
two `Symbol::intern`s), `dispatch_qualified_call` ~8k (splits and re-maps the qualified name, walks
the MRO, `collect_class_attributes`, `declares_user_new`), `run_resolved_method_compiled_or_treewalk`
~11k for an empty body.

None of these is a hotspot on its own. The cost is that every layer re-derives facts a plan already
holds for the unwrapped call.

### 1.3 What does not work

- Routing a Method-object call to `call_method_with_values` was measured at +22% (it is a slow-path
  entry, and AGENTS.md bans new uses of it anyway).
- Trimming the layers one by one: each is 2-10% of the call. Reaching Method::Protected's target
  (2x rakudo) needs the plan, not ten trims.

## 2. Decision

**A Method-object call and a deferred call (`callsame`, `nextsame`, `callwith`, `nextcallee`)
replay the same `MethodCallPlan` a plain call site replays, and nothing on the deferral path deep-
clones a `MethodDef`. A wrapped method gets a plan only if, after those two, the wrapped path is
still the bottleneck (§3).**

The decisions are ordered by reach and risk, and they land in this order (§6).

### D2. `DeferralEntry::Candidate` holds `Arc<MethodDef>` (first)

`def: Box<MethodDef>` becomes `def: Arc<MethodDef>`, shared with the registry's own `Arc`. A
deferral frame copy is then a refcount bump, and the def's memoized `frame_plan` stays warm
instead of being rebuilt on a cold clone per call. This helps every `callsame`/`nextsame`/
`nextcallee` in the program, wrapped or not (the 12 construction sites in
`method_dispatch_frame.rs`, `builtins_dispatch_next.rs`, `accessors_state.rs` and
`methods_mixin_role_deferral.rs`). The one site that mutates its copy
(`dispatch_next_candidate`'s `mut method_def`) uses `Arc::make_mut` on its local copy; the
registry's copy is unaffected, as today. No behaviour change.

### D5. A Method object replays the receiver's plan when it names the same def (second)

Both entries into `call_method_object_instance` take this path: the value call
`$obj.$meth(...)` (AttrX::Mooish's `invoke-opt`; measured at ~30k Ir per call today) and the
direct call `$meth($obj, ...)` / `&m($obj)` / `.^find_method(...)(self)`.

- The call looks up the plan for (receiver class, method name, argument type keys) with the same
  key, generation check and per-call checks a plain site uses.
- It replays the plan only when the plan's resolved def is the object's own def (pointer equality
  of the `Arc`) **and** the object's `RoutineCell` carries no chain. Otherwise (an ancestor's method
  called on a subclass that overrides it, a role method, a `.clone`d object with its own cell, any
  wrapped object) it keeps today's path, which runs the object's chain as ADR-21055 requires.
- No plan yet for the key: today's path runs and is asked to install one, exactly as a plain lane
  miss does.

### D4. A deferred call into a planned candidate enters the planned frame (third)

When `callsame`/`nextsame`/`callwith`/`nextcallee` advances to a `Candidate`, it looks up the plan
for (receiver class, the candidate's method name, the type keys of the arguments actually handed
on). If that plan resolves to the candidate's def, the call enters the frame the plan decided
(slot, lean or fast binder, ADR-18393), and runs the plan's **per-call** checks
(`container_params`, `named_slurpy`, the private-method caller test, the lean argument check) on
those same arguments. Any mismatch keeps `call_compiled_method`'s gate. A `callwith` with
arguments of other types simply keys a different plan.

### D1. A wrapped method has a plan (conditional, fourth)

Lands only under §3's condition. If it does:

- **Scope of the guard change.** Only the plain-lane plan lookup changes: `vm_call_method_plain_early_lane`,
  `vm_jit_site_arm` and the late plan gate stop skipping on `method_name_ever_wrapped` and ask
  per def instead. Every other lane keeps the name-based guard unchanged: built-in method wraps
  (`builtin_method_wrap.rs`, ADR-21132's rows), the constructor/`bless`/`clone` lanes, attribute
  accessors and pseudo-methods.
- **Which cells count.** The per-def test is "the def's `RoutineCell` has a chain, **or** the
  method entry's dispatcher cell (`DISPATCHER_WRAP_IDX`) has one". A `proto`'s wrap lives on the
  dispatcher cell, not on the winning candidate's cell (rakudo:
  `M.^find_method('p').wrap(-> |c { "WP:" ~ callsame })` gives `WP:int`). A multi whose dispatcher
  cell has a chain stays on the by-name tail; only a single-candidate method's own chain is planned.
- **The plan holds the cell, not a copy of the chain.** `WrappedPlan` records the `RoutineCell`
  and reads its wrappers on every replay (one `RwLock` read, small next to the ~25k the replay
  costs). A chain edit that is not a registry write (`propagate_mixin_update_by_arc` rewriting
  wrapper values in place through `cell.edit_wrappers`, `fresh_clone_cell`,
  `take_scope_routine_prototype`) is then seen by the next call by construction. What the plan
  caches is only what the cell cannot change: the deferral template for the inner candidate
  (`owner`, the `Arc<MethodDef>` of D2, `wraps_spliced: true`) and the MRO tail.
- Per call the replay pushes the deferral frame from the template (a `Vec` of `Arc` clones), reads
  the cell's outermost wrapper and calls it.

### D3. A `(|c)` wrapper binds its capture directly (conditional, last)

Lands only with D1. A wrapper whose signature is **exactly** `(|c)` (a sub or block), or a
method's `(|c)` with only the implicit invocant, binds the capture from the argument vector: one
`Capture` built from the slice, skipping `bind_function_args_values_inner`. Nothing in the general
binder applies to a bare `|c` (no type check, no `where`, no Junction autothreading: a capture
parameter takes a Junction as it is). Any other signature, `($x, |c)` included, keeps the general
binder: there `$x` is an `Any` positional, so a Junction argument must autothread. The capture
keeps the argument containers the general binder would give it, so a `callsame` through it still
writes back to an `is rw` parameter of the inner method.

## 3. Expected effect, and when the wrapped part lands

From §1.2's rows, per call:

| case | now | after | how |
| --- | ---: | ---: | --- |
| Method-object call, either entry | ~30-34k | ~5k | D5: a plain planned call plus the object's attribute reads |
| any `callsame`/`nextsame` (deferral) | - | -4.7k | D2 removes two `MethodDef` deep clones and the cold `frame_plan` |
| deferred call into a planned candidate | ~9.7k | ~2-3k | D4: the planned frame instead of the full gate (as written, only when the receiver's own plan resolves to the candidate: the wrapped case; see below) |
| wrapped, `callsame` | 64.9k | ~50k with D2+D4; ~25k with D1+D3 | D1 removes re-resolution (~4.2k) and the per-call dispatch-frame build; D3 the binder (~11k → ~1k) |

D4 as written reaches only the case where the receiver's plan resolves to the candidate (the
wrapped case). In the common inheritance case (`B.m` doing `callsame` into `A.m` on a `B`), the
`(B, m)` plan resolves to `B`'s def and D4 falls back. The D4 slice PR settles whether to key the
deferred lookup on the candidate (a qualified `A::m` plan for the receiver class, which keeps
receiver-specific facts such as attribute defaults) to widen it; that does not change this ADR's
decision.

D2 and D5 are broad: every deferral, and every Method-object call (MOP-heavy modules,
AttrX::Mooish). D1 and D3 mainly serve Method::Protected, a niche dist whose files already pass.
So **D1 and D3 land only if, after D2, D5 and D4, a re-measure of Method::Protected `t/01-basic`
still shows the wrapped path (the wrapper closure's bind plus the by-name tail) as its bottleneck.**
Otherwise #12875 closes with the numbers, and D1/D3 are not implemented.

The wrapper closure frame (~8k) stays either way: it is ADR-18393 stage 3's (closures enter the
slot frame), #19693's track.

## 4. Consequences

- Method-object and deferred calls share the plain call's plan. The by-name paths stay as the
  guard-miss fallback only (no new slow path).
- `DeferralEntry` loses its deep-clone semantics (D2).
- Plans grow by one optional field only if D1 lands; a program without wraps pays nothing.
- Tests to pin, per slice:
  - D5: a Method object of an ancestor's method called on a subclass that overrides it runs the
    ancestor's body; a wrapped Method object runs its chain; a `.clone`d and re-wrapped object runs
    its own chain; `$obj.$meth(...)` and `$meth($obj)` agree.
  - D4: `callwith` with differently typed arguments; an `is rw` parameter written through
    `callsame`; a private method reached by `nextsame`.
  - D1 (if it lands): `.wrap` and `.unwrap` between two calls of one site; a mixin that rewrites
    the wrapper in place (`propagate_mixin_update_by_arc`); a `proto` wrap; a wrapper that unwraps
    itself during `callsame` (the frame pushed from the old template finishes; the next call sees
    the new chain, as today).

## 5. Alternatives

- **Status quo plus trims** (§1.3). Each trim is 2-10%; together they do not reach 2x.
- **Inline the wrapper into the call site at compile time.** A wrap happens at run time, after the
  site is compiled, so the site would need deoptimization. That is far more machinery than this
  gain justifies.
- **A separate wrap-chain or Method-object cache keyed by (class, method).** It would duplicate the
  plan table's key, invalidation and threading rules (ADR-15737 D1 already rejected a third
  resolution cache).

## 6. Slice order and open questions

1. D2 (stand-alone, no behaviour change).
2. D5 (Method-object calls, both entries).
3. D4 (deferred calls into planned candidates).
4. Re-measure Method::Protected `t/01-basic`. D1 then D3 only if §3's condition holds; otherwise
   close #12875 with the numbers.

Open: whether D3's capture-only bind should also apply to plain closures called with `|c` outside
wraps (`-> |c { ... }`). It would be measured separately, and only if D3 lands.
