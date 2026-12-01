# ADR-19693: An rw argument binds the caller's container, addressed by `(code, slot)`; readonly is an attribute of the caller's slot

- **Status**: Accepted (maintainer decision 2026-11-30, on #19697; proposed 2026-11-30)
- **Issue**: [#19693](https://github.com/tokuhirom/mutsu/issues/19693), a child of
  [#18393](https://github.com/tokuhirom/mutsu/issues/18393). The maintainer resumed ADR-18393 on
  2026-11-29, after D3 and string-concat landed.
- **Related**:
  - [ADR-18393](18393-slot-frame-without-env-overlay.md) (Accepted). This ADR is the
    prerequisite that paused it after stage 1 (#18393 comments 7058624330, 7058631307). It
    replaces ADR-18393 D2's stage-2 sentence "the binder's rw check asks the argument's source
    code for `readonly_code_params`, through … `pending_call_arg_sources`" with D2 below. The rest
    of ADR-18393 stands.
  - [ADR-0018](0018-slot-addressed-lexical-capture-and-env-sync.md): slot-addressed shared cells.
    These are the containers D1 binds.
  - [ADR-0067](0067-a-routine-hands-back-the-container-it-was-given.md) (`RwArgCalleeMark`), [ADR-0109](0109-native-is-rw-scalar-parameter-reaches-the-light-call-fast-paths.md) (the light positional
    `is rw` cell) and `MethodContainerBind` / `LightSigillessBind`: the cell routes that already
    exist for the light paths. D1 generalises them.
  - [ADR-17376](17376-readonly-sigilless-term-state-in-its-slot.md) and its 2026-11-29 amendment
    (#19669): a readonly term's verdict is a fact of its slot, and a light sigilless parameter's
    verdict lives in the frame. D2 generalises both.
  - [ADR-19613](19613-given-topic-in-a-frame-slot.md) D3, "the rw route is the cell, nothing
    else". D1 is the same rule for call arguments.
  - [ADR-19599](19599-call-operands-are-borrowed-and-a-gc-node-has-one-count.md): borrowed call
    operands. Its lanes refuse a call with arg sources, so they are unaffected.
  - #18267 (O2, the binder core): D1 changes what the binder binds, not how a plan is picked.
  - #19694: the semantics bug this work fixes on the way (§1.3).

## 1. Context

### 1.1 How a variable argument reaches the callee today

For each argument, a call site emits an *arg-source* descriptor (`add_arg_sources_constant`,
`src/compiler/mod.rs`). The descriptor is one of:

- `NIL`: no source;
- `Pair(name, Int(slot))`: a local of the caller;
- `Str(name)`: a captured outer lexical, an `our`/dynamic/attribute name, an env-held `$_`, or a
  named `key=var` form;
- `TRUE`: a slip.

`decode_arg_sources_shared` turns the descriptor into `pending_call_arg_sources` (the names) and
`pending_call_arg_source_slots` (name → slot) on every call.

When the callee binds an `is rw`, `is raw`, sigilless, `|c` or `@`/`%`-sharing parameter, two
things happen.

**W, the writeback.** The callee records `(param, source name)` in `rw_bindings`. At exit it
writes the parameter's final value into the caller's variable **by name, through the `Env`**:
`apply_rw_bindings_to_env`, `apply_pending_rw_writeback`, `apply_pending_caller_var_writeback`
and kin. The caller's env tier is reachable only because the callee's overlay is a child of it.

**R, the readonly check.** The callee asks **by name** whether the caller's variable is readonly,
to refuse an `is rw` bind. The probes are `readonly_kind`, `is_readonly_sym`,
`lexicals.readonly_vars` and the env key `__mutsu_sigilless_readonly::`.

A slot frame (ADR-18393) has no env tier. So W would write into the slot frame's *caller's*
caller, and R would admit an rw bind of a readonly slot. That is why ADR-18393 D2 has to refuse
every body that passes a variable to a call.

### 1.2 The inventory, re-counted on `main` @ `83b8ab5e`

The unit is the one used on 2026-11-21: one place that reads or writes the caller's variable by
name for writeback (W), or asks by name whether it is readonly (R). A binder region that pushes
several entries for one parameter shape counts once. A drain counts once, with its caller count
noted.

| class | 2026-11-21 | now | change |
| --- | ---: | ---: | --- |
| W, writeback by name | 28 (quoted as "~27") | **29** | +1: `write_back_light_sigilless_topics` (#19455 / ADR-19613's slot topic) |
| R, readonly by name | 13 (quoted as "~11") | **15** | +1 new: the light sigilless topic check. +1 missed before: `vm_call_light_sigilless.rs:169` |
| slot-aware, but the value still goes through `env().get(name)` | 8 | **9** | +1 missed before: `LightSigillessBind`'s readonly/alias by name |
| **total** | 49 | **53** | |

No old site has been removed. The changes since 2026-11-21 *narrowed* some of them:

- #19669 drops a readonly light sigilless parameter's source at decode time, so that argument no
  longer reaches R1-R3/R7 or the binder's W regions.
- #19585 / ADR-19613 bind `given $x`'s `$_` to `$x`'s cell, so writes through that topic need no
  writeback.
- ADR-19599's lanes refuse calls with sources, so they add nothing.

One name-keyed exit write the old list missed is added here: `merge_sigilless_alias_writes`
(`runtime_shared_vars.rs:789`, 3 callers).

**W, by layer (29):**

| layer | sites |
| --- | --- |
| general binder | 11: `binding_signature.rs` regions B1-B9 (`+@a is raw` 1882, alias slurpy 2392, named `@`/`%` share 2888, named rw scalar 2923, positional rw/raw 3402-3600, readonly `@`/`%` 3640, sigilless alias key 3912-4034, fast-path `@`/`%` 4202, `rw_shared_cell_key` 4232-4300), plus `capture_param_containers.rs` and `call_capture.rs` |
| exit appliers | 6: `apply_rw_bindings_to_env` (5 callers), the method exit (`vm_method_dispatch.rs:1009-1191`), `vm_call_named_inner.rs` (3 regions), the closure exit and topic alias (`vm_closure_dispatch.rs:1754-1863`, `1077-1133`), `write_back_light_sigilless_topics` |
| builtins | 6: `listop_functions.rs:61`, `builtins_collection_classify.rs:140` (`:into`), `vm_range_int_bounds.rs:36`, `accessors_stash.rs:551` (via `vm_call_method_ops.rs`), `subscript_bind.rs` → `place.rs:141` + `vm_hash_key_bind_assign.rs:61`, `vm_rw_arg_cell.rs` |
| drains | 4: `apply_pending_rw_writeback` (64 call sites in 32 files), `carried_runtime_name_writes` (3), `propagate_pending_caller_writes` (2), `apply_pending_caller_var_writeback` (20) |
| other | 2: `vm_helpers_lazy.rs:2192-2254` (lazy-force reconcile), `vm_call_light_runtime_names.rs:19` |

**R (15):**

- `binding_signature.rs:3379`, `:3407`, `:3998-4034`;
- `capture_param_containers.rs:131`;
- `args_matching.rs:110`, `:718`, `:743`, `:1181`;
- `vm_method_container_params.rs:268`;
- `vm_rw_arg_cell.rs:30`, `:92`;
- `vm_closure_dispatch.rs:366`;
- `vm_hash_key_bind_assign.rs:72`;
- `vm_call_light_sigilless.rs:169`, `:282`.

**Which sites know the slot.** The compiler bakes the slot only for a *positional* source that is
a local of the caller.

- **The slot is in hand on the common path:** about 18 of the 29 W sites and 12 of the 15 R sites.
  Only B5, `fold_rw_writeback_slots`, `caller_slot_cell` and the light binders actually use it.
- **Name only, by construction:**
  - named `key=var` arguments (B3, B4, C1's named arm, `:into`);
  - env-held `$_` (the closure topic alias, the light topic's env branch);
  - the runtime-name and retain-on-miss drain sets.
- **Name only, because of redispatch:** `callsame`/`nextsame`, proto `{*}`, wrap chains and
  `find_method` intercepts re-set the names. The first bind already consumed the slot map.

**Cell routes that exist already.** These are the light-path routes:

- ADR-0109's light positional `is rw` boxes the caller's slot into a cell, with no exit writeback;
- `MethodContainerBind` (`RelayHeld(slot)` / `Promote(slot)`);
- `LightSigillessBind`;
- `caller_slot_cell`, the one place a callee reads a caller slot through the call-frame record;
- ADR-0067's `RwArgCalleeMark`, which passes the container for element arguments (`$A[2]`);
- ADR-0018's captured cells.

Even these mirror the cell into the env by name (`vm_data_ops.rs:636/696`,
`publish_rw_arg_cells`). Everything that goes through the general binder or the named, closure or
method slow exits writes back by name only.

So mutsu has **two rw mechanisms**, a cell route and a by-name exit writeback. Which one a call
gets depends on which binder it reached.

### 1.3 What rakudo does, pinned before any change

An `is rw` / `is raw` / sigilless parameter is **bound to the caller's container**, and nothing is
copied at exit. A readonly argument (a value, a literal, a readonly parameter, a value-bound
variable) has no container, so an `is rw` parameter refuses it. Here is rakudo 2026.11 on
`tmp/wb-semantics.raku`; it becomes the stage-1 test, §4:

| # | case | rakudo | mutsu `83b8ab5e` |
| --- | --- | --- | --- |
| 1 | `inc($a)` with `$x is rw` | `$a` becomes 2 | same |
| 2 | the caller's closure reads `$b` **during** the call, after `$x = 10` | sees 10 | same |
| 3 | assigning to a plain parameter | dies | same |
| 4/5 | `is raw` and sigilless relay to an `is rw` callee | writes through | same |
| 6 | a plain parameter relayed to `is rw` | `X::Parameter::RW` | same |
| 7 | `is copy` relayed to `is rw` | writes the copy only | same |
| 8/9 | a literal, or a readonly sigilless term, to `is rw` | `X::Parameter::RW` | same |
| **10** | **`my $i := 5; inc($i)`** | **`X::Parameter::RW`** | **accepted: #19694** |
| 11 | `$x = 42; die` inside the callee | the caller sees 42 | same |
| 12/13 | array or hash element to `is rw` | writes the element | same |
| 14/15 | method, and pointy block | writes through | same |
| 16 | a closure inside the callee writes the rw parameter | the caller sees 99 | same |
| 17 | a `start` block inside the callee writes the rw parameter | the caller sees 5 | same |

Cases 2, 11, 16 and 17 are the ones an exit-time writeback gets wrong by construction: the write
has to be visible before, or without, a normal exit. mutsu passes them today through the cell
routes where those apply, and elsewhere through extra exit machinery: retain-on-miss sets and the
closure rejoin of ADR-0018 cells. With a container, those cases are what you get for free.

### 1.4 What is at stake

The figures for ripemd and regex-global come from #19686's P2 handover. The other rows are
measured below (§5).

| workload | what the prerequisite unblocks |
| --- | --- |
| `bench-ripemd-rounds` | the `reduce` lambda (`rotl($A[2], 10)`, 3,202 general closure entries) entering a light frame |
| `bench-regex-global` | 5,400 general closure entries |
| AttrX::Mooish probe | ~37 fast-binder method frames per round, every one passing variables |
| `bench-json-fast-encode` | `jsonify(\obj)`, `str-escape(\text)`, `pretty-*` |
| `bench-class` | nothing directly: its methods pass no variables. It needs ADR-18393 stage 2's admission of *calls*, which this ADR also unblocks, because the classifier can then admit a call op |

## 2. Decision

### D1. An rw-capable parameter binds the caller's container. Nothing is written back by name

When a binder binds an `is rw`, `is raw`, sigilless, `|c`-captured or `@`/`%`-sharing parameter
to an argument whose source is a variable, it binds the **caller's container**. That covers every
binder: general, fast, light, method, closure, named, proto and redispatch.

| source | the container |
| --- | --- |
| a caller local, `Slot(n)` | the cell in `(caller code, caller locals base + n)`, reached through the call-frame record (`caller_code` and the locals base, as `caller_slot_cell` does today). If the slot holds a plain value, it is promoted to a shared cell in place (ADR-0018's cell, the operation `capture_rw_arg_cell` performs today) **without** the env mirror |
| a captured outer lexical | its ADR-0018 cell. The descriptor gains a `Captured(i)` shape naming the free-variable index, so no name is resolved |
| an element (`$A[2]`, `%h<k>`) | the element container, as ADR-0067's `RwArgCalleeMark` passes it today |
| a named `key=var` argument | the same as positional: the descriptor bakes `Slot(n)` / `Captured(i)` for named arguments too |
| `our` / dynamic / attribute | the stash entry's container, the dynamic's container, or the attribute cell (ADR-18356). Each is a container already; it is passed, not resolved at exit |
| anything else (an env-held `$_` in a `NAME_VIEW` body, an `EVAL`-introduced name) | the descriptor stays `ByName`. Only a body that already has a name view can produce one (ADR-18393 D2), so the name route stays correct there |

Consequences:

- **No exit writeback for a container-bound parameter.** `rw_bindings` entries,
  `pending_rw_writeback*`, `pending_caller_var_writeback` and the exit appliers serve `ByName`
  sources only. The callee writes the cell, and the caller reads it on its next `GetLocal`.
  Rakudo cases 2, 11, 16 and 17 then hold by construction, so the retain-on-miss and closure-rejoin
  machinery stop being needed for them.
- **The cell carries the variable's type constraint.** The constraint is a fact of
  `(code, slot)`, the slot's declared type. It is attached when the slot is promoted, not looked up
  by name (`register_container_cell_constraint_for_name` today).
- **A redispatch keeps the containers.** `callsame`/`nextsame`/proto `{*}`/wrap re-bind from the
  already-built argument list, whose rw positions now *are* the containers. They no longer re-set
  names.
- **Native variables keep their path.** A native `my int $x` passed to a native `is rw` parameter
  binds a native reference today. It is promoted only if raku's semantics require it; the stage-1
  tests pin both spellings.

### D2. Readonly is an attribute of the source slot, checked as "is there a container"

Whether an argument may be bound rw is decided once, **at the call site's decode**, from
`(caller code, slot)`. It is never decided by a name lookup in the callee.

- **Static readonly slots** are a compile-time per-chunk bitset, `CompiledCode::readonly_slots`.
  It covers:
  - a non-`is rw`/`is copy` parameter;
  - a readonly sigilless term (ADR-17376 D1, `readonly_term_slot`);
  - **a value-bound `my $x := <non-container>`**, which fixes #19694.

  Binding a container (`my $x := $y`) does not set the bit. The run-time `:=` op clears an
  optimistic bit if the bound value turns out to be a container.
- **Run-time verdicts** (a sigilless or `is raw` parameter, readonly when bound to a value and
  writable when bound to a container) live in the frame record. They extend the 2026-11-29
  amendment's `light_sigilless_marks` from the light frame to every frame kind, as a bitmap over
  the frame's parameter slots, saved and restored with the record.
- `decode_arg_sources_shared` already drops a readonly term's source (ADR-17376) and a readonly
  light sigilless parameter's source (#19669). It now drops **every** readonly source, by these
  two tests. The callee then sees exactly what rakudo's binder sees: a value with no container.
  - An `is rw` parameter refuses it with `X::Parameter::RW`.
  - An `is raw` parameter binds the value.
  - A multi candidate with an `is rw` parameter does not match.
- The 15 R sites reduce to one question that needs no name: "is this argument a container?"

`lexicals.readonly_vars` and `__mutsu_sigilless_readonly::` stay for the by-name *assignment*
checks a `NAME_VIEW` body still makes (`EVAL "\$x = 1"` on a readonly name). Whether they can be
retired for all frames is §7's open question.

### D3. The record already has what the callee needs, and no new state goes on `Interpreter`

The call-frame record already carries `caller_code` and the caller's locals base. ADR-18393 D1's
slim record keeps both. D1 and D2 read them through the record, not the env. The run-time readonly
bitmap of D2 is part of the record, so the frame keeps one record per call and no new field goes
on `Interpreter` (AGENTS.md).

Any `unsafe` read of `caller_code` (as in `caller_slot_cell`) keeps a `// SAFETY:` comment. No new
`unsafe impl Send/Sync` is introduced. A promoted cell is an ordinary `Arc`-backed container, so a
callee thread writing it (case 17) is exactly as safe as a closure capture today (ADR-12814).

### D4. ADR-18393's classifier admits calls with arg sources

With D1 and D2 in place, ADR-18393 D2 changes:

- a call op whose descriptor is all `NIL` / `Slot` / `Captured` / element **no longer sets
  `READONLY_OBS`**;
- a `ByName` entry sets `NAME_VIEW`, the same as the by-name read that produced it.

A slot frame then never receives a by-name writeback, because its body cannot produce a `ByName`
source. **Debug invariant:** a name drain never sees a source whose caller is a slot frame.

## 3. Risks

| risk | handling |
| --- | --- |
| Promoting a slot to a cell makes later reads of it dereference | Only slots passed to an rw-capable parameter are promoted, and only on first such call. That is the cost ADR-0018 already pays for captured variables. The JIT reads cells already. The per-call measurement in each stage's PR checks it |
| A missed binder keeps writing back by name, so both routes write | Each stage removes a whole layer's name route and asserts in debug builds that a `Slot`/`Captured` source never reaches a name drain. The two routes cannot both write one variable without tripping the assert |
| Type constraints, `Proxy`, `is default`, native types | Pinned per stage against `raku` before the change (§4 S1). A `Proxy` in a slot is a container already and is passed as is |
| Redispatch (`callsame`, proto, wrap) loses the container | The redispatch rebinds the built argument list, which now holds the containers. Pinned in S1 |
| Ecosystem behaviour drift | Each stage runs ADR-18393's parity set (CSS::Properties, Red, AttrX::Mooish, Monad, MCP::Server::Tool::Web) against the ledger before auto-merge |
| Trust boundaries (docs/security.md) | None crossed: no code loading, no new file I/O, no new `unsafe impl`, and no recursion sized by input |

## 4. Stages

Each stage is one PR. Each PR is measured (callgrind slopes plus wall A/B per `perf-tuning`) and
runs the parity set.

1. **Pin.** A `t/` file with rakudo's answers: the 17 cases of §1.3, plus named rw, `|c` relay,
   `*@a is raw`, proto, `callsame`, wrap, multi with an `is rw` candidate, a typed variable
   violated through rw, a native rw, and a `Proxy`. #19694 is fixed here with D2's value-bound
   readonly bit.
2. **Readonly as a slot attribute (D2).** Add `readonly_slots` and the frame-record bitmap, make
   the decode-time drop general, and reduce the R sites to the container question.
3. **Positional rw/raw/sigilless in the general binder (D1).** Cover B5, B7, B9, the method and
   closure exits, and `apply_rw_bindings_to_env` for `Slot` sources. Remove the env mirror from
   `capture_rw_arg_cell` / `publish_rw_arg_cells`.
4. **Named, slurpy, `|c` and `@`/`%` sharing.** Cover B1-B4, B6, B8 and C1/C2, add the `Captured(i)`
   and named-`Slot` descriptor shapes, and keep the containers through redispatch.
5. **Builtins and drains.** Move L1-L6 to containers, narrow the drains to `ByName`, and add D4's
   debug invariant.
6. **ADR-18393 stage 2 proper**, now admissible: `FrameNeeds` admits calls (D4), plus
   slot-only declarations, the fast binder's frame, and the light closure entry for ripemd.

## 5. Expected gain

Stages 1-5 are mostly a correctness and simplification gain (AGENTS.md "Gain"). They remove
one of two rw mechanisms and fix #19694. Their own Ir change is the name writeback they delete,
measured below. The speedup comes in stage 6 and ADR-18393's later stages, which these stages
unblock.

**Measured on `main` @ `83b8ab5e`.** Profiling build, callgrind, `BENCH_DET=1` (one workload run,
no warm-up iterations), second run after a warming run so the module cache is warm. Shares are of
whole-program Ir, which includes startup and compile, so they are slightly *under* the timed
section's share. The family buckets are self cost from `cg-summary.py`:

| family (self cost) | ripemd-rounds | regex-global | json-fast-encode | class |
| --- | ---: | ---: | ---: | ---: |
| total Ir | 347.4M | 172.3M | 309.0M | 127.2M |
| name-keyed `Env` (overlay inserts and drops, `cow_mut`, clone, plus by-name reads) | 7.86% | 4.14% | 4.05% | 0.34% |
| general frame entry, self (`call_compiled_closure_in_unit`, the positional light sub entry) | 7.92% | 1.95% | 3.82% | 0.01% |
| frame record (call frame, routine frame) | 0.77% | 0.36% | 0.83% | 0.00% |
| writeback and readonly (arg sources, readonly marks and undo, sigilless binds) | 1.28% | 0.23% | 0.90% | 1.16% |
| declaration bookkeeping (`SetVarDynamic`, `env_free_slot`) | 0.00% | 0.01% | 0.06% | 2.83% |
| **frame-attributable upper bound** | **17.8%** | **6.7%** | **9.7%** | **4.0%** |

The `Env` row includes by-name reads (`get_sym` 2.32% and `walk_with_fallback` 0.80% on ripemd;
`walk_with_fallback` 1.44% and `get_sym` 1.00% on encode). Part of those reads is the frame
entry's own parameter and alias inserts and lookups, and part is O1's (#18274) by-name reads of
free variables. So each upper bound has an O1-shaped share that this line of work does not remove.

**Expected, per workload:**

| workload | gain | needs | notes |
| --- | --- | --- | --- |
| `bench-ripemd-rounds` | **≈ 12-17%**, ceiling 33% | stages 1-6 | P2 (#19686) measured the general closure entry at ~19k Ir per call over 3,202 entries: ~17% explicit, ≤ 33% inclusive with its callees. The bucket total above (17.8%) agrees. The lambda passes `$A[2]` (an element: ADR-0067's container, already) and a slip of `$A[1..3]` to calls, so D1/D2 plus stage 6's light closure entry admit it |
| `bench-regex-global` | **≈ 4-7%**, ceiling 11% | stages 1-6 | 5,400 general closure entries. P2's ceiling is 11%; the buckets put the frame-attributable part at 6.7% |
| `bench-json-fast-encode` | **≈ 5-8%** | stages 1-6 + ADR-18393 stage 4 (subs) | Its helpers run on the positional light sub path with `\obj`-style sigilless parameters. The light path already keeps their verdict in the frame (#19669), but the frame still builds an overlay and resolves names. 9.7% is the frame-attributable bound |
| `bench-class` | **≤ 4%** | ADR-18393 stage 2's slot-only declarations, not D1/D2 | Its methods already run as ADR-19599 kernels (no frame at all). What is left is `workload`'s declaration bookkeeping (2.83%) and the readonly-mark probes of loop variables (1.16%: `sigilless_slot_readonly_marked`, 24,004 calls). D2's static readonly bitset replaces the probe. The 1.89x rakudo gap there is in construction and the call-site layers (ADR-19599 §3), not in frames |
| AttrX::Mooish probe | **≈ 5-8% per round** | stages 1-6 + ADR-18393 stages 3 and 5 | Carried over from #18393 (2026-11-21, 4.586M Ir per round), not re-measured: method frames ≈ 6-8% if every frame were admitted, closures ≈ 3%, statics ≈ 2.5%, overlapping. The ~37 fast-binder method frames per round all pass variables (`CallMethodMut` with `arg_sources`), so none can be admitted before D1/D2 |

These are upper bounds for the frame line of work as a whole (this ADR plus ADR-18393 stages
2-6), not for stages 1-5 alone. Stages 1-5's own Ir change is the writeback/readonly row (0.2-1.3%)
minus the cost of promoting a slot to a cell on its first rw bind. Each stage's PR re-measures
these benches and the Mooish probe and reports the change against this table.

## 6. Alternatives rejected

- **Keep the exit writeback and address it by `(code, slot)` instead of name.** It is cheaper to
  build, since it changes only the drains' key. But it keeps the second mechanism. Cases 2, 11,
  16 and 17 would still need their flushes, and every new binder would have to remember to fold its
  writes. That is the dual mechanism AGENTS.md "Gain" counts as debt.
- **Cellify every caller variable that is ever passed to a call.** It is simple, but it promotes
  slots whose callee never binds rw (most calls), so every read in the caller pays a dereference.
  D1 promotes lazily, at the first rw bind.
- **Decide rw-ness at the call site from the callee's signature.** The callee is not known
  statically (late-bound methods, multis, wraps). D1 decides in the binder, which knows the
  parameter.

## 7. Open questions

- Can `lexicals.readonly_vars` and the `__mutsu_sigilless_readonly::` keys be retired for every
  frame, once D2 covers call arguments and ADR-17376 covers terms? The answer is the stage-2 roast
  run.
- Can `ByName` vanish entirely once O1 (#18274) addresses free variables statically? This ADR
  does not need it to.
