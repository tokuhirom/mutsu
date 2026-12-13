# ADR-12875: Wrapped-method and Method-object calls replay the method call plan

- **Status**: Proposed (2026-12-14)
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

**A wrapped-method call and a Method-object call replay the same `MethodCallPlan` a plain call
site replays. The wrap chain becomes part of what the plan records, read from the method's cell;
nothing is re-resolved per call.**

### D1. A wrapped method has a plan

- `method_call_plan_for` no longer refuses a def whose `RoutineCell` carries a chain. It records a
  `WrappedPlan` beside the frame decision: the chain's wrappers as they are now (outermost first,
  each a `Value` handle plus its compiled closure), and the deferral template for the inner
  candidate (`owner`, an `Arc<MethodDef>` shared with the registry, `wraps_spliced: true`) followed
  by the MRO tail the current `push_wrapped_method_dispatch_frame` computes.
- **Invalidation.** `.wrap`, `.unwrap` and `WrapHandle.restore` are registry writes today (the
  plan module docs: "the plan table is cleared on every registry write ... a wrap"). They stay
  writes, so a plan never outlives the chain it recorded. No new stamp.
- The `method_name_ever_wrapped` skip in the early lanes becomes a per-def test: "this def's cell
  has a chain" sends the lane to the wrapped replay instead of the by-name tail.
- Per call the replay pushes the deferral frame from the template (a `Vec` of `Arc` clones, no
  `MethodDef` deep clone), then calls the outermost wrapper.

### D2. `DeferralEntry::Candidate` holds `Arc<MethodDef>`

`def: Box<MethodDef>` becomes `def: Arc<MethodDef>`, shared with the registry's own `Arc`. A
deferral frame copy is a refcount bump, and the def's memoized `frame_plan` stays warm. This is a
prerequisite of D1 and also helps every `callsame`/`nextsame` path that does not go through a plan
(the 12 construction sites in `method_dispatch_frame.rs`, `builtins_dispatch_next.rs`,
`accessors_state.rs`, `methods_mixin_role_deferral.rs`).

### D3. A capture-only wrapper binds its capture directly

A wrapper whose signature is `(|c)`, `($x, |c)` or a method's `(|c)` with the implicit invocant
binds the capture from the argument vector: one `Capture` value built from the slice, no pass
through `bind_function_args_values_inner`'s general signature machinery (type checks, named
promotion, `where` clauses: none can apply to a bare `|c`). Decided once per wrapper closure when
the plan records it (D1); any other signature keeps the general binder.

### D4. The next candidate replays the inner plan

When `callsame`/`nextsame`/`callwith`/`nextcallee` advances a frame built from a `WrappedPlan`
to its `Candidate`, it enters the inner method through the frame the plan decided (lean or fast
binder, ADR-18393), with the plan's `LeanMethodCall`, instead of `call_compiled_method`'s gate. A
`callwith` with arguments whose type keys differ from the plan's falls back to today's path.

### D5. A Method object replays the receiver's plan when it names the same def

A direct call of a Method object (`$meth($o, ...)`, `&m($o)`) whose cell carries no chain looks
up the plan for (receiver class, method name, argument keys). If the plan's resolved def is the
object's own def (pointer equality of the `Arc`), the call replays it; otherwise (an ancestor's
method called on a subclass instance that overrides it, a role method, a `.clone`d object with its
own cell) it keeps today's path. A Method object whose cell has a chain runs the chain as ADR-21055
requires, then D4 applies to its inner call.

## 3. Expected effect

From §1.2's rows, per call:

| case | now | after | how |
| --- | ---: | ---: | --- |
| wrapped, `callsame` | 64.9k | ~25k | D1 removes re-resolution (~4.2k) and the probe; D2 the clones (~4.7k); D3 the binder (~11k → ~1k); D4 the gate (~9.7k → ~2k) |
| wrapped, Method::Protected shape | ~110k | ~45k | the same, plus `nextcallee` building its callable from the template |
| Method-object call | 33.7k | ~5k | D5: a plain planned call plus the object's two attribute reads |

The wrapper closure frame (~8k) stays: it is ADR-18393 stage 3's (closures enter the slot frame),
issue #19693's track.

Method::Protected `t/01-basic`: its loop is wrapped calls under `Lock.protect`, and `Lock.protect`
alone is near rakudo (0.044 s vs 0.027 s per 20k). The wrapped call is ~75% of an `is protected`
call today, so the file should drop by roughly half. #12875's close condition (2x rakudo) likely
also needs the closure frame from stage 3.

## 4. Consequences

- One path for a method call with or without wrappers. The by-name tail stays as the guard-miss
  fallback only (no new slow path).
- Plans grow by one optional field; a program without wraps pays nothing (the field is `None`).
- `DeferralEntry` loses its deep-clone semantics. Nothing mutates a `MethodDef` taken out of a
  deferral entry except `dispatch_next_candidate`'s `mut method_def`, which becomes
  `Arc::make_mut` on its local copy (the registry's copy is unaffected, as today).
- Risk: a plan replaying a stale chain. D1 relies on wraps being registry writes; a test pins that a
  `.wrap` between two calls of the same site is seen by the second call, and `.unwrap` likewise.

## 5. Alternatives

- **Status quo plus trims** (§1.3). Each trim is 2-10%; together they do not reach 2x.
- **Inline the wrapper into the call site at compile time.** A wrap happens at run time, after the
  site is compiled; the site would need deoptimization, which mutsu does not have.
- **A separate wrap-chain cache keyed by (class, method).** It would duplicate the plan table's key,
  invalidation and threading rules (ADR-15737 D1 already rejected a third resolution cache).

## 6. Open questions

- Whether D3's capture-only bind should also apply to plain closures called with `|c` outside
  wraps (`-> |c { ... }`): likely yes, but it is measured separately.
- Slice order: D2 first (stand-alone, no behaviour change), then D1+D4 together, then D3, then D5.
