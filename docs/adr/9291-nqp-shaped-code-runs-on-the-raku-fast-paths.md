# ADR-9291: nqp-shaped code runs on the same fast paths as the equivalent Raku

- **Status**: Accepted (2026-12-19, tokuhirom)
- **Deciders**: tokuhirom, Claude
- **Issue**: [#9291](https://github.com/tokuhirom/mutsu/issues/9291)
- **Related**:
  - [ADR-0121](0121-instance-attributes-live-in-per-class-slots.md): per-class attribute slots.
    The plain-class rows of #9291 (`$!x`, accessors, `.new`) are done through it. This ADR
    covers what is left: the `nqp::` rows.
  - [ADR-19288](19288-native-int-num-kernels.md): loop kernels, their closed op list, and
    bail and rerun. Stage N1 below makes `nqp::while` loops reach them.
  - [ADR-0115](0115-core-type-names-in-nqp-operands-fold-at-parse-time.md) and
    [ADR-0117](0117-str-methods-and-nqp-ops-share-one-routine.md): how `nqp::` operands and
    string ops compile today.
  - [ADR-0097](0097-a-binding-descriptor-addressed-by-slot.md) and
    [ADR-0055](0055-closure-free-vars-resolve-to-their-own-binding.md): binding descriptors and
    closure captures. Stage N2 must keep both.

## 1. Context

### 1.1 Why now

The user decided on 2026-12-18 (JST) that #9291 stays open and gets fixed. The reason is the
`::Fast` and lizmat-style modules, which are written in `nqp::` on purpose. They are a large
share of the ecosystem's hot library code (`JSON::Fast`, `Hash::Agnostic`, `ParaSeq`,
`String::Utils`, `Array::Sorted::Util`, `Map::Match` and so on).

A count over 267 such distributions (auth `zef:lizmat` plus every name containing `Fast`)
gives the most used ops:

| op | uses | op | uses |
|---|---:|---|---:|
| `if` | 229 | `while` | 99 |
| `stmts` | 176 | `bindattr` | 98 |
| `add_i` | 169 | `getattr` | 82 |
| `istype` | 144 | `sub_i` | 78 |
| `elems` | 142 | `push` | 78 |
| `create` | 134 | `chars` | 68 |
| `iseq_i` | 115 | `substr` | 64 |
| `eqaddr` | 112 | `decont` | 62 |
| `const` | 105 | `bindkey` / `atkey` | 44 / 41 |

So the hot code is nqp control flow (`while`, `if`, `stmts`) over native-int ops, plus the
object-model ops (`create`, `bindattr`, `getattr`, `istype`). It also uses `:=` everywhere:
`my $x := nqp::...` and `$x := ...` inside loops.

### 1.2 Measurements (2026-12-18, main `1633d9e5f1` plus merged perf PRs)

These are single-op loops inside a sub that TRIR declines (it reads an outer `my`), like most
module code. "Ir" is the callgrind slope per iteration, measured as the difference between
2,000 and 12,000 iterations. "ns" is release wall time per iteration, measured as the
difference between 100k and 1.1M iterations, best of 3. Rakudo is 2026.07.

| loop body | mutsu Ir | mutsu ns | rakudo ns |
|---|---:|---:|---:|
| `while $i < $n { $i = $i + 1 }` (Raku) | 9 | ~1 | ~1 |
| `nqp::while(nqp::islt_i($i,$n), $i = nqp::add_i($i,1))` | 3,499 | 219 | 46 |
| + `$t = nqp::getattr(@r, List, '$!reified')` | +3,445 | +294 | ~0 |
| + `nqp::bindattr($o, P, '$!a', $i)` | +1,929 | +97 | ~0 |
| + `nqp::bindattr_i($o, P, '$!b', $i)` | +1,961 | +107 | ~0 |
| + `$t = nqp::create(P)` | +3,786 | +386 | +28 |
| + `$t = nqp::hash()` | +3,114 | +239 | +44 |
| + `nqp::bindkey($h, 'k', $i)` | +10,037 | +986 | +65 |
| + `$t = nqp::atkey($h, 'k')` | +3,303 | +258 | ~0 |
| + `$t = nqp::istype($o, P)` | +4,013 | +293 | ~0 |
| + `nqp::if(nqp::iseq_i($i,-1), $t = 1, $t = 2)` | +2,521 | +165 | +35 |

`:=` measured the same way, in a plain Raku `while` loop:

| loop body | mutsu Ir | mutsu ns | rakudo ns |
|---|---:|---:|---:|
| `$t = $u` (assign) | 173 | 27 | ~0 |
| `$t := $u` (`$t`, `$u` declared before the loop) | 16,441 | 1,306 | ~0 |
| `$t := $w` (`$w` an outer `my`) | 21,345 | — | — |
| `$t := 5` | 6,062 | — | — |
| `my $t := $u` (declared in the body) | 2,067 | — | — |

### 1.3 Where the time goes

1. **The nqp loop is a raw jump loop.** `compile_nqp_sunk_loop` (crates/mutsu-compiler,
   `nqp_forms.rs`) emits `JumpIfFalse` and `Jump`. Loop kernels start only at
   `OpCode::WhileLoop` (src/vm/vm_loop_kernel_types.rs). So an nqp loop is never compiled,
   and every iteration runs in the interpreter.
2. **Native-int nqp ops are generic calls.** `nqp::islt_i` and `nqp::add_i` go through
   `exec_nqp_op` and then `nqp_pure::eval`. That is about 385 Ir per op, with operand
   unwrapping (`native_int_operand`). The Raku `<` and `+` on `my int` locals are typed
   opcodes that the kernel and TRIR already know.
3. **`:=` to an existing local takes the general store.** `exec_set_local_op_store` resolves
   the name through the unit-lexical world, shared variables and `Symbol::intern` on every
   execution (`unit_scope_lexical_bind`, `unit_lexical_slot_replace`,
   `set_shared_var_sym`, `MetaNs::key_for_str`). It does this even when the compiler knows
   the target is a slot of its own frame that no closure captures.
4. **Object-model ops have per-site memos, but the hit is still generic.**
   - `NqpAttrCSite` already folds the literal name. But `nqp_getattr_named` still goes
     through `as_map()`, `get_vivify` and a twigil fallback probe.
   - `bindkey` / `atkey` / `istype` / `create` take the generic op body, which re-checks
     the receiver's kind every time.
   - `bindkey` also goes through the container-store path (~10k Ir).

## 2. Decision

nqp-shaped code compiles to the same opcodes as the equivalent Raku, wherever the meanings
match. Where they don't match, a per-site guard picks the direct path. Four stages, each
measured before the next starts.

### D1. Native-int and native-str nqp ops compile to the typed Raku opcodes

Closed list, the first version:

- `add_i`, `sub_i`, `mul_i`
- `islt_i`, `isle_i`, `isgt_i`, `isge_i`, `iseq_i`, `isne_i`
- `bitand_i`, `bitor_i`
- `iseq_s`, `isne_s`, `chars`, `ordat`

When every operand is statically a native int (an `int` local, an int literal, or another
op on this list), these compile to the opcodes that `+`, `-`, `*`, `<`, `==` and friends
emit for `my int` operands.

- **Results.** The comparisons answer an `int` (0 or 1), not a `Bool`. In a condition
  position (`nqp::if`, `nqp::while`, `nqp::unless`, `nqp::until`, the ternary) only the
  truth value is observable, so the Bool-producing opcode is used. In a value position, the
  existing int-from-truth conversion follows it.
- **Wrapping.** `add_i` and friends wrap at 64 bits. That matches what the `my int`
  opcodes already do; a test pins the overflow case.
- **Untyped operands.** An operand that is not statically native (`$x` untyped) keeps
  today's `exec_nqp_op` call. NQP's conversion of such an operand is not the Raku
  operator's, so no lowering there.

### D2. A sunk `nqp::while` / `nqp::until` is a `WhileLoop`

A sunk `nqp::while(cond, body)` whose body has no `last` / `next` / `redo` is compiled into
the `WhileLoop` shape that the Raku `while` statement compiles to. Bodies that do have those
already use the registered-loop form. `nqp::repeat_while` and `nqp::repeat_until` keep the
jump form in this ADR.

- **Value.** The loop's value stays `Nil`, as today.
- **`nqp::stmts` and `nqp::if` bodies.** These are already inlined, so the body is ordinary
  straight-line code. Loop kernels then admit or decline it with the rules they already
  have; nothing in the kernel op list changes.
- **Kill switch.** `MUTSU_NQP_WHILE_LOOP=off` restores the jump form. It goes into
  `compile_inputs::environment_fingerprint`, so it does not reuse precompiled units.

### D3. `:=` to an own-frame, uncaptured scalar is a slot bind

The compiler knows when the target of `$t := expr` is:

- a `$` local of the current frame,
- not captured by any closure in the routine (the capture set ADR-0055 computes),
- not a unit lexical, not a dynamic (`$*x`), not `state`, and not `our`.

For such a target it emits `BindLocalSlot { slot, source }`. The op does what the general
store already does for this case, without any name resolution:

- **Source is a variable.** The source's container (its `ContainerRef`, or the cell the
  bind source resolves to) is stored into the slot. Both names then share one container,
  as rakudo's bind does.
- **Source is a value.** The value is stored as the slot's raw binding, with the readonly
  binding marker that the general path sets today (ADR-11142).
- **Binding descriptor.** The slot's binding descriptor (ADR-0097) is updated the way the
  general path updates it, so later reads see the same constraint and readonly answers.

When any of the conditions is not known at compile time, the general path stays. The bound
is checked by a debug-build cross-check: under `cfg(debug_assertions)`, the slot bind also
runs the general path's resolution and asserts that it would have written the same slot.

### D4. Object-model op sites answer from a guarded direct path

Each site keeps one guard word (the receiver's class layout id, or the receiver's value
kind) and the direct answer for that guard:

- **`getattr*` / `bindattr*` / `p6bindattrinvres`** with a literal class and name. Resolve
  `(layout id, slot index)` once. On a hit, read or write the ADR-0121 slot directly; a
  native-typed op converts as `NqpAttrConv` does today. A miss (another class, a `Match`, a
  `Capture` storage name, `IO::Path` views, an un-slotted attribute) takes today's
  `NqpAttrSite::run`.
- **`create`** with a bareword class. Cache the class's `NativeCtorPlan`, which `.new`
  already builds, and allocate from it directly.
- **`istype`** with a bareword type. Cache the answer per receiver class layout id, since
  the answer for an instance depends only on its class. Type objects, junctions and
  subsets take the generic path.
- **`hash`, `atkey`, `bindkey`, `existskey`** with a literal key. When the receiver is a
  plain `Hash` / `Map` storage, pre-intern the key and read or write the `HashData` entry
  directly; `bindkey` stores the value as the container without itemizing, as NQP does.
  Anything else (`Hash::Agnostic` objects, typed hashes, `Proxy`) takes the generic op.

### D5. Invalidation, miss cost, kill switches and debug cross-checks

This section collects, per decision, what makes a cached or lowered answer stale, what a miss
costs, how to turn the decision off, and what a debug build checks.

**Invalidation.**

- *Rebinding an `nqp::` op (D1, D2).* Not possible. An `nqp::` name is resolved by the
  compiler, not looked up at run time, and a program cannot declare or wrap one; rakudo
  behaves the same way. D1 and D2 are compile-time choices with no run-time state to
  invalidate. Their only input is the operand's static type, and a native `int` local cannot
  hold anything else. A routine compiled before a `MUTSU_*` switch changes is not reused,
  because the switch is in `environment_fingerprint`.
- *Rebinding a variable (D3).* D3 is decided per bind site at compile time, from the frame's
  slot table and capture set. Nothing changes them at run time. A closure created later in
  the same routine is part of the capture set the compiler already computed. `EVAL` in the
  routine makes every local "maybe captured", so D3 declines for the whole routine.
- *Layout change (D4 attribute ops).* A cached site is keyed by `ClassLayout::id`. A layout
  is immutable: `augment` or a late role composition gives the class a new layout id
  (crates/mutsu-core `attr_map.rs`). An instance built from the new layout misses the site
  and refills it. Instances built from the old layout keep their old id, which still matches
  their own slots, so a hit on them is still correct. No epoch check is needed.
- *Type-graph change (D4 `istype`, `create`).* Both answers depend on more than the
  layout: `istype` on the MRO and roles, `create` on the class's constructor plan. So the
  site stores `types.registry_write_generation()` with its answer, as today's `NqpIsTypeSite`
  does for built-in kinds. A registry write (a new class, `augment`, a role composition, a
  `^add_method`) moves the generation, and every such site misses on its next run.
- *Hash ops (D4).* There is no cache to invalidate. The guard is the receiver's value kind,
  checked on every execution (a plain `Hash`/`Map` storage, not a typed hash, `Proxy` or
  object).

**Miss cost.** A miss costs one guard compare plus today's path, which is the cost of the
§1.2 rows. A refill is one more atomic store. A site that sees several layouts in turn
(polymorphic) keeps only the last one, like `AttrSiteCaches`. Its worst case is therefore
today's cost plus about 10 Ir per execution, never more. No site does an O(n) walk to fill
itself beyond what today's path already does.

**Kill switches.** Each is read once per process, is part of
`compile_inputs::environment_fingerprint`, and restores today's code exactly:

| switch | turns off |
|---|---|
| `MUTSU_NQP_TYPED_OPS=off` | D1 (the native nqp ops stay `exec_nqp_op` calls) |
| `MUTSU_NQP_WHILE_LOOP=off` | D2 (the jump-loop form) |
| `MUTSU_BIND_LOCAL_SLOT=off` | D3 (every `:=` takes the general store) |
| `MUTSU_NQP_SITE_DIRECT=off` | D4 (every object-model op takes its generic body) |

**Debug cross-checks** (`cfg(debug_assertions)`, so the debug `cargo test` and the gate's
debug `prove` run them):

- *D1.* The lowered opcode's result is compared with `nqp_pure::eval` on the same operands,
  for every execution.
- *D3.* The slot bind also runs the general path's name resolution and asserts that it would
  have written the same slot and the same container.
- *D4.* Every hit is compared with the generic op's answer on the same operands. A bind is
  compared by reading the attribute or key back through the generic op after the store.
- *D2.* No run-time cross-check, because it is a code-shape change. Instead, the
  differential fixture runs every nqp loop shape in the tests with `MUTSU_NQP_WHILE_LOOP=off`
  and with it on, and compares the output (as ADR-22513 V3 did with `MUTSU_KERNEL=off`).

### D6. Stages, measurements and stop rules

Each stage is one PR with a t/ test, a news entry and `// Cost:` notes. Numbers use the
§1.2 method, and the table is recomputed in the PR.

| stage | content | gate (Ir per iteration) |
|---|---|---|
| N1 | D1 + D2 | empty nqp loop ≤ 50 (from 3,499) when every op is on the list |
| N2 | D3 | `$t := $u` in a loop ≤ 300 (from 16,441) |
| N3 | D4 attribute ops and `create` | each row ≤ 300 over the loop |
| N4 | D4 `istype` and hash ops | each row ≤ 300 over the loop |

- **Stop rule.** If a stage misses its gate by more than 2x after a fix attempt, the PR
  reports why and the stage stops there. The user decides whether it continues.
- **Close condition for #9291.** Every row of §1.2 is within 2x of rakudo in wall time,
  measured inside a TRIR-declined sub. A new bench file `benchmarks/bench-nqp-hot-paths.raku`
  is added in N1, covering the §1.2 rows in the same style, so the det series tracks it.

## 3. Consequences

- `::Fast` / lizmat-style code gets loop kernels and typed ops where Raku code already has
  them. Code that mixes nqp and Raku in one loop gains as well.
- D3 also speeds up plain Raku code that rebinds a variable inside a loop.
- **New compiler decisions that can be wrong.** D1 typing and D3 eligibility can both make
  mistakes; a wrong decision is a wrong answer, not a crash.
  - Mitigation: closed lists, the D5 debug cross-checks, and one kill switch per decision
    (D5).
  - Tests: t/ tests per stage pin the edge cases (overflow wrap, an int result in value
    position, a bind to a captured variable, a bind inside a closure, the D4 guard misses).
- The roast and fez sweeps are the backstop. They exercise `nqp::` in Rakudo-Core-derived
  code and in modules.

## 4. Alternatives considered

- **Make loop kernels recognise raw backward jumps instead of D2.** This would need a
  second loop-shape detector, with its own bail and rerun points. Compiling to `WhileLoop`
  reuses everything the kernels already do, so this was rejected.
- **A separate nqp-only fast interpreter.** It would duplicate the VM for a subset of
  code, so it was rejected.
- **Only D4, as #9291 originally scoped.** The measurements show the loop (3.5k Ir) and
  `:=` (16k Ir) cost as much as or more than the object ops. Fixing only D4 would leave
  module loops 10-50x slower than rakudo.

## 5. Open questions

- `nqp::repeat_while` / `repeat_until` and `nqp::for` are left on their current forms. They
  are much rarer in the count (under 10 uses each).
- Whether `nqp::atpos` / `bindpos` on a native array (`IterationBuffer`, `list_s`) also
  get a D4-style direct path. Measure after N4.

## Amendment 1 (Accepted, 2026-12-19, tokuhirom): object, hash and bind ops inside loop kernels

### A1.1 Why

N1 and N2 are merged or in review: an empty `nqp::while` costs 14 Ir per iteration
(PR 22731), and a scalar rebind costs about 300 over the loop (PR 22747). N3 then ran
into a floor that D4 as written cannot pass. Every op below forces its loop out of the
loop kernel. The loop then runs op by op through the JIT's step shims, and that alone
costs about 820 Ir per iteration (the empty loop with `MUTSU_KERNEL=off`). Measured on
main plus PR 22747 (release, callgrind slope, TRIR-declined sub, `/tmp` probe in the
style of §1.2):

| op in the loop | Ir per iteration | op's own cost (`exec_nqp_*_op`) |
|---|---:|---:|
| none (kernel) | 19 | |
| none, `MUTSU_KERNEL=off` | 824 | |
| `$s = nqp::add_i($s, nqp::getattr_i($c, Cell, '$!count'))` | 2,604 | 949 |
| `nqp::bindattr_i($c, Cell, '$!count', $i)` | 2,177 | 942 |
| `nqp::bindattr($c, Cell, '$!value', $s)` | 2,153 | |
| `nqp::create(Cell)` | 3,600 | 1,340 |
| `nqp::istype($c, Cell)` as a condition | 3,476 | |
| `nqp::atkey($h, 'k')` / `existskey` / `bindkey` | 3,568 / 2,951 / 6,868 | |

A guarded direct path (D4) removes most of an op's own cost: the class operand memo,
the attribute map probe and the per-op bookkeeping. One step of it (create's container
keys precomputed) took `create` from 3,600 to 3,470. Even an op cost of zero leaves a
row at about 1,000. The N3 gate is 300 over the loop, so D4 alone misses it by more
than 3x, and the stop rule in D6 applies.

Wall time says the same. `benchmarks/bench-nqp-hot-paths.raku`, 20,000 iterations per
part: `objects` takes 46 ms against rakudo's 0.42 ms, `hashes` 9.9 ms against 0.56 ms,
and `rebind` 34 ms against 0.34 ms. The close condition (within 2x of rakudo) needs
these loops to run as native loops, as `count-odd` already does (0.67 ms against
2.4 ms).

### A1.2 Decision

D4 stays, as the per-op path outside loops: module code calls these ops in method
bodies at least as often as in loops, and there the op's own cost is what counts. Add
D7:

**D7. Loop kernels take the object, hash and bind ops of nqp-shaped loops.** Each kind
reuses kernel machinery that already exists, with the same entry checks and per-read
guards, and bails to the generic path (ADR-19288 D5) on any miss:

- **Attribute reads on a carried object.** `getattr` / `getattr_i` / `_n` / `_s` with a
  literal class and name, on an `SlotKind::Obj` slot, become an `InlineOp::Read` of the
  attribute's layout slot (ADR-0121), as an accessor call does under ADR-22416. The
  read re-checks the layout, both registry generations and the spec epoch
  (`loop_obj_read`), and the value kind fixed at entry.
- **`istype` on a carried object** with a bareword type: answered once at entry, since
  the layout guard fixes the class. It is a constant inside the kernel, re-checked by the
  same guard.
- **Native attribute writes.** `bindattr_i` / `_n` (and `bindattr` of an `Int` / `Num`
  lane value into an attribute whose slot holds that kind) go to the iteration's store
  buffer and are written by its commit through a new `loop_obj_write` helper (§A1.3).
  The commit checks the same guards as a read, plus the slot's kind. ADR-22416's
  soundness argument ("the region writes no object") becomes: the region writes an
  object only in an iteration's commit, after that iteration's last read of it and its
  last bail point; every inlined read goes through `loop_obj_read` on the live slot; and
  a write never changes a slot's kind. So an inlined accessor still answers what the
  call would.
- **`create` of a bareword class** whose result is stored into a slot and used only by
  the attribute ops above in the same iteration becomes a virtual object (ADR-22539
  `K::Virt`). It is materialized by the existing virtual-object exit path when the slot
  is live after the loop. Anything else (the object escapes into a call, a hash, an
  array) declines, as ADR-22539 does today.
- **Hash ops with a literal key** on a carried hash slot (`nqp::hash()` storage or a
  plain `Hash`): `atkey` and `existskey` use the `vm_kernel_hash` helpers that `%h<k>`
  reads already use. `bindkey` goes to the store buffer like an attribute write and is
  committed the same way (§A1.3), storing the value as NQP does, without itemizing. Typed, object or `Proxy` hashes decline.
- **Binds.** `BindLocalScalar` (D3) and a bind to an `Int` / `Num` / `Str` value join
  the kernel op list as lane copies when both slots are lanes of the same kind. The
  value and array binds that D3 leaves on the general store (`$t := 5`, `$t := @a`) get
  a slot path first (stage K0), the same way D3 did, with the same debug cross-check.

Kill switch: `MUTSU_KERNEL_NQP_OBJ=off` turns D7 off; `MUTSU_KERNEL=off` still turns all
kernels off.

### A1.3 Why a bail after a write is safe (K2, K4)

A loop kernel's bail reruns the whole iteration on the generic path from the state
the iteration began with (ADR-19288 D5): the carried slots are written back as they
were at the iteration's start, and nothing resumes mid-iteration. A slot write fits
that, because the kernel only writes slots back at exit or bail. A write into an
object or a hash does not: it is visible at once, so a rerun after it would see the
written value, and an `add_i(getattr_i(...), 1)` would be applied twice.

So D7's writes do not write when they run. They use the scheme ADR-22710 D3 uses for
phase steps, per iteration instead of per call:

- **Buffer.** `bindattr*` in the kernel appends `(object, layout slot, value)` to the
  kernel's per-iteration store buffer; `bindkey` appends `(hash, key, value)`. Nothing is
  written yet.
- **No read after a write.** The typing pass refuses a region that reads an attribute
  (or a key) of an object (or a hash) after it writes it in the same iteration, and a
  second write to the same attribute or key. With that rule a read never needs to look
  in the buffer, and the buffer holds at most one entry per target.
- **Commit at the end of the iteration, all or nothing.** After the iteration's last op,
  the commit first re-checks every entry's guard (layout id and registry generations
  for an attribute, storage identity and kind for a hash, the value's kind against the
  slot's), and bails if any fails. Only then does it write every entry. The commit
  holds no other bail point, and a write that passed its guard cannot fail, so the
  commit is the iteration's last place to bail and it bails before its first write.
- **Hence.** Any bail in an iteration, the commit's own included, happens before that
  iteration wrote anything. The generic rerun starts from exactly the state the kernel
  saw, and each write happens once: in the kernel's commit or in the rerun, never both.
  A virtual object (K3) is kernel-local until the exit path materializes it, so its
  field writes are lane writes and fall under the slot rule above.
- **Other threads.** They see an iteration's writes together, at its commit. That is
  one of the interleavings the generic path can produce, since nothing orders another
  thread's reads against the middle of an iteration.

K2 and K4 test this with a fixture that forces a bail after the last write of an
iteration (an `Int` overflow in a later op) and before it (a guard miss), on reads that
depend on the written value (`bindattr_i($c, C, '$!n', getattr_i($c, C, '$!n') + 1)`),
and compares kernel on and off with rakudo's answers.

### A1.4 Stages

| stage | content | gate (Ir per iteration, over the empty kernel loop) |
|---|---|---|
| N3a | D4 for attribute ops and `create` (per-op path) | each op's own cost ≤ 300 |
| K0 | slot path for value and array binds | `$t := 5` and `$t := @a` ≤ 300 over the step loop |
| K1 | attribute reads and `istype` on carried objects | each row ≤ 50 |
| K2 | native attribute writes | each row ≤ 50 |
| K3 | `create` as a virtual object | `objects` bench part within 2x of rakudo |
| K4 | hash ops on carried hashes | `hashes` bench part within 2x of rakudo |

N4 (D4 for `istype` and hash ops outside loops) follows K4. The close condition for
#9291 is unchanged.

### A1.5 Consequences and risks

- The writes in K2 change a soundness argument in ADR-22416. §A1.3 is what keeps it:
  writes are committed only at the end of an iteration, after its last bail point.
  K2 also carries a differential fixture with writes interleaved with inlined accessor
  reads.
- `vm_loop_kernel_obj*.rs` and `vm_loop_kernel_virt.rs` are shared with the ADR-22416 /
  ADR-22539 work. Each stage checks with the owning thread before it touches them.
- More kernel op kinds mean more entry checks. A loop with no nqp op pays nothing new,
  because the typing pass only looks for these ops when the region holds an `NqpAttrC`,
  `NqpCreateC` or nqp hash op.

## Amendment 2 (Accepted, 2026-12-19, tokuhirom): a hash read after a write in the same iteration reads the buffer

### A2.1 Context

K4 (hash ops on carried hashes) starts from the bench's `hashes` part:

```raku
nqp::while(nqp::islt_i($i, $n), nqp::stmts(
    nqp::bindkey($h, nqp::if(nqp::iseq_i(nqp::bitand_i($i, 1), 1), 'odd', 'even'), nqp::add_i($i, 0)),
    nqp::if(nqp::existskey($h, 'odd'), ($hits = nqp::add_i($hits, 1))),
    ($i = nqp::add_i($i, 1))));
```

§A1.3's "no read after a write" rule declines it: the `existskey($h, 'odd')` reads a key
that the `bindkey` before it may have written in the same iteration. The same holds for
the common nqp idiom of writing a key and reading it back later in the loop body. The
rule was there so that a read never needs to look in the buffer. For attributes (K2) the
buffer is keyed by a layout slot fixed at compile time, so the rule costs little. For
hashes the key is a value, so the rule would turn away most loops that write a hash.

### A2.2 Decision

**D8. A hash read after a write in the same iteration reads through the buffer.** For a
carried hash slot:

- **One buffered write per hash per iteration.** The region may hold one `bindkey` site
  per carried hash, at the loop body's top level (not inside an inner loop). Its key is a
  `Str` constant or a two-way select between `Str` constants (`nqp::if(c, 'a', 'b')`). Its
  value is an `Int` or a `Num`. A second `bindkey` site on the same hash declines, as a
  second write to one attribute does under §A1.3.
- **Keys are compared as ids.** At typing time every `Str` constant used as a key of that
  hash gets a small id, equal ids for equal strings. The buffer holds the written key's id,
  its value and a "written" flag that is cleared at the start of each iteration.
- **A read checks the buffer first.** `existskey` and `atkey` with a constant key compare
  their id with the buffered one when the write site may have run before them in the
  iteration. On a match, `existskey` answers 1 and `atkey` the buffered value. Otherwise
  they read the hash through the `vm_kernel_hash` helpers, as D7 says. A read before the
  write site needs no check, so `if !existskey(...) { bindkey(...) }` costs nothing extra.
- **The buffer belongs to one hash, and only one name reaches it.** The buffer is per
  carried hash slot, so a read compares keys only for the slot it reads. At entry the
  kernel takes the identity of the storage each carried hash slot holds, and declines when
  two carried slots (or a hash slot and any other carried slot) hold the same storage, as
  K2 does for objects by instance id. Inside the loop, a `:=` or store into a hash slot
  declines at typing time, and the per-op guard re-checks that the slot still holds the
  storage seen at entry (a miss bails). So the slot a read names is the only way the
  region reaches that hash, and comparing key ids for that slot is enough.
- **Every other read of a written hash after its write declines.** Only `existskey` and
  `atkey` with a constant key look in the buffer. A read the buffer cannot answer (a
  non-constant key, `elems`, iteration, `deletekey`, passing the hash to a call, reading
  the slot as a value) declines the region at typing time when it can come after the
  write site in the iteration, as §A1.3 says. Before the write site, the D7 reads that
  the kernel takes are allowed as they are.
- **The commit is unchanged.** It re-checks the hash's guard (storage identity, a plain
  `nqp::hash()` storage with bare values, no type meta, no `is default`) and the value's
  kind, then inserts the key, as `nqp::bindkey` does on the generic path.

§A1.3's "Hence" still holds: the buffer is still the only place a write goes before the
commit, so any bail in an iteration happens before the iteration wrote anything, and the
generic rerun starts from the state the kernel saw. A read through the buffer answers what
the generic path answers at that point, because the generic path wrote the same key and
value just before it. Attributes keep §A1.3's rule unchanged.

K4 covers `nqp::hash()` storage only (bare values). A plain Raku `Hash` (whose `atkey`
hands out the value's container) declines; it can follow later under D7 if a measured
loop needs it.

Kill switch: `MUTSU_KERNEL_NQP_OBJ=off` covers D8 as it covers D7.

### A2.3 Tests

The K4 fixture compares kernel on and off with rakudo's answers on: a write then a read
of the same key; a write then a read of another key; a read before the write
(`unless existskey { bindkey }`); a bail after the write (an `Int` overflow in a later op);
a guard miss (the hash slot rebound to another hash during the loop); and the hash read
after the loop.

## Amendment 3 (Accepted, 2026-12-19, tokuhirom): any-value results stored into a scalar, and the remaining binds

### A3.1 Context

After K0-K4, N4 and the once-per-run scalar binds, the §1.2 rows measured on a release
build of main (ns per iteration, as in §1.2) are:

| row | mutsu | rakudo | status |
|---|---:|---:|---|
| Raku and nqp `while`, `assign`, `istype`, `bindkey`, `if` | 0.3-50 | 1.9-80 | within 2x |
| `$t := $u`, `$t := 5`, `$t := @a` | 0.8-1.0 | 1.9 | within 2x |
| `$t = nqp::atkey($h, 'k')` | 352 | 9.2 | out |
| `$t = nqp::create(P)` | 186 | 16.9 | out |
| `$t = nqp::getattr(@r, List, '$!reified')` | 146 | 10.3 | out |
| `$t = nqp::hash()` | 126 | 20.1 | out |
| `nqp::bindattr($o, P, '$!a', $i)` | 119 | 32.4 | out |
| `nqp::bindattr_i($o, P, '$!b', $i)` | 57 | 8.9 | out |
| `my $x := $u` (declared in the body) | 130 | 1.9 | out |
| `$t := $w` (`$w` an outer `my`) | 1,878 | 1.9 | out |

The first four "out" rows share one cause: the loop stores an op's result into a plain
`my $t`, and the result is not an `Int`, `Num` or `Str` (a VM object, a fresh instance, a
fresh hash, a missing key's null). Loop kernels only have lanes for those three kinds
(and `Rat`), so the region declines and every iteration runs on the stepped path. D7 took
`create` only when its result is bound (`$c := nqp::create(C)`) and then used as a
virtual object; module code just as often assigns it, or assigns a value it only passes
on later.

The last two rows are bind shapes D7 does not fuse yet: a declaration bind in the body
(`SetVarDynamic` + the bind store) and a bind whose source is an outer lexical
(`GetLexFree` + `WrapVarRef` with no slot).

`bindattr` and `bindattr_i` are in the kernel or close to it; their rest is the write's
lock and guard (K2) and the boxed-value check. They are left to a later measurement and
are not part of this amendment.

### A3.2 Decision

**D9. A scalar the region only stores to holds any value in a value lane.** A carried
local qualifies when it is a plain, untyped `$` scalar, has no name-based reader
(`needs_env_sync` false), is not `state` or `our`, is not captured by a closure, and the
region never reads it (no `GetLocal` of it, no bind of it, no other op naming it) and only
stores into it the result of one of the D10 producers. Then only its last stored value
matters, and nothing inside the region can observe the slot.

"Never reads it" is checked on the region's ops and on the slot's metadata, and excludes
every way the slot could be reached other than by its own stores:

- no closure in the region captures it, and it is not in the code's captured or rebound
  slots (`box_captured_lexicals`, `rebound_slots`), so no closure made before the loop
  holds its cell either;
- no op takes a reference to it: no `\$t` capture, no `$t.VAR`, no `WrapVarRef` /
  `MakeVarRef` of the slot, no argument passed as the container (`is rw`, `is raw`,
  a positional `$t` the callee could bind);
- the region makes no call at all (as for D7's binds), so no callee can reach the slot by
  name through `CALLER::` / `OUTER::` or a dynamic lookup.

- **Lanes.** The loop context holds, per such slot, an owned `Value` for the iteration
  (`cur`) and one for the last finished iteration (`done`), plus a "stored" flag. A store
  replaces `cur` (dropping the old value). The iteration's end moves `cur` to `done`.
- **Exit.** When the run stored into the slot, the exit path stores `done` into the slot
  through the generic scalar store (the `SetLocal` of the value, container and type
  checks included), once.
- **Bail.** A bail drops `cur` and stores `done` (if any iteration finished with a store)
  before the iteration reruns on the generic path, which then stores again. So the slot
  holds what the generic path would have left after the last finished iteration, as
  ADR-19288 D5 requires. A value produced in the bailed iteration (a fresh instance or
  hash) is dropped unobserved; the rerun produces its own.
- **Every other way out is one of those two.** A kernel region has no `last` / `next` /
  `redo` / `return` / `die` op of its own: a `last` or `next` the compiler lowers to a
  jump leaves through the loop's normal exit (so the exit write-back runs), and any other
  control op, a throwing op or a `LEAVE`-type phaser inside the body declines the region at
  typing time. An op that could raise inside the region is a helper that declines instead
  of raising, so the iteration bails (write-back of `done`) and the rerun on the generic
  path raises the exception, runs `LEAVE` phasers and unwinds exactly as without kernels.
  A phaser of the enclosing block runs after the kernel returned, so it sees the slot
  after the exit or bail write-back.

**D10. Producers that feed a value lane.** Each is one helper call that returns an owned
`Value` (or declines, bailing the iteration):

- `nqp::atkey($h, 'k')` with a constant key on a K4 hash: any value, null included,
  through the D8 buffer when it applies, else `nqp_hash_key::atkey_in_hash`, the one
  implementation N4 shares with the op table.
- `nqp::getattr($o, Class, '$!name')` with a literal class and name: on a carried user
  object through the K1 read (any value kind now, not only `Int` / `Num`); on a local the
  region does not write (a builtin's storage such as `@r`) through the per-site
  `NqpAttrSite` path the generic op uses.
- `nqp::create(Class)` with a bareword class: the same allocation as `NqpCreateC`
  (`nqp_create`), with the class resolved at entry and guarded by the type registry
  generation, as K3 does.
- `nqp::hash()`: a fresh empty storage, the same constructor as the generic op.

Every producer reuses the generic op's own implementation for its answer, so a lane
holds exactly the value the generic path would store.

**D11. Declaration binds and outer-source binds join the once-per-run rule.** The
compiler fuses `my $x := $u` in a body (a plain untyped `$x`, no trait, not captured) and
`$t := $w` with `$w` an outer `my` into bind ops with a slot path and a debug
cross-check against the general store, as D3 and K0 did. A loop kernel then runs them
once per run under D7's bind rule (no call in the region, no other use of either slot or
of the outer name, one bind per target). The general store's own cost (the env name
mirror) is #22399's work and stays there; D11 only covers the fused shapes.

Kill switch: `MUTSU_KERNEL_NQP_OBJ=off` covers D9-D11 as it covers D7.

### A3.3 Stages and stop rules

| stage | content | gate (wall, per iteration) |
|---|---|---|
| K6 | D9 lanes with the `atkey` and `hash` producers | both rows within 2x of rakudo |
| K7 | `create` and `getattr` producers | both rows within 2x of rakudo |
| K8 | D11 binds | both rows within 2x of rakudo |

If a producer's own helper cost keeps its row above 2x after its stage, the stage stops
there and reports the measured split (helper, lane, loop) before more work, as D6 says.

### A3.4 Tests

Each stage adds a differential fixture run with kernels on and off and compared with
rakudo's answers: the slot read after the loop; a loop with no iteration (the slot keeps
its old value); a bail after the store in an iteration (an `Int` overflow in a later op);
`last` out of the body after a store; an exception thrown in the iteration after a store
(caught after the loop) and a `LEAVE` of the enclosing block reading the slot; a closure,
`\$t` or `$t.VAR` in or before the loop (each must keep the loop off the value lane);
a fresh instance or hash stored and then used after the loop (identity checks: two runs
give two objects); and, for D11, a closure made before the loop that sees the target.
