# ADR-20111: A parameter returned bare into a call argument owes its Scalar instead of allocating it

- **Status**: Accepted (approved by the maintainer, 2026-12-03: Option S)
- **Issue**: [#20111](https://github.com/tokuhirom/mutsu/issues/20111) (carrier); perf goal
  [#20099](https://github.com/tokuhirom/mutsu/issues/20099)
- **Related**:
  - [#17094](https://github.com/tokuhirom/mutsu/issues/17094): a routine's plain parameter
    returned bare is its own read-only `Scalar`, a fresh one per call, as in rakudo.
  - [ADR-19288](19288-native-int-num-kernels.md) amendment A2: inside a native int kernel the
    same fact travels as a result bit, and the Scalar is made only at the kernel→interpreter
    boundary. This ADR is the interpreter's counterpart for one consumer shape.

## 1. Context

Since #17094, `sub s($k) { $k }; s(1).VAR.^name` is `Scalar`, and every call hands out a fresh
read-only `ContainerCell`. The cell is observable:

- `.VAR`;
- `=:=` (`s($v) =:= s($v)` is False);
- binding (`my $r := s(1); $r = 2` dies "Cannot assign to a readonly variable");
- an `is raw` / `is rw` / sigilless parameter (`sub r(\x) { x.VAR.^name }; r(s(1))` is
  `Scalar`);
- itemization of a list value (`for f((1, 2)) { }` iterates once).

Allocating it costs ~460 Ir per call with the JIT off: the `Gc` allocation, the cycle
collector's acyclicity bookkeeping (`currently_acyclic`), the drop, and the reads through the
cell. JIT-off `fib` measured +15.35% and `bench-tak` +19.87% against `649f5eb3a6`. #20099's
close condition is ±1% for both.

**Two consumer shapes account for those rows.**

- *An operator operand* (`fib($n - 1) + fib($n - 2)`). The operator reads the value and never
  the container. #20099's first slice handles this with a compile-time per-call-site mark
  (`StaticArgTypes::with_value_only_result`), carried into the callee's `RoutineFrame` by the
  positional light call path. The consumer is fixed at compile time, so the slice is sound.
- *A call argument* (`tak(tak($x - 1, $y, $z), ...)`). The inner result is an argument of the
  outer call. Eliding its Scalar is equivalent only when the outer callee's parameter at that
  position binds by value. That is the case for a plain `$` parameter: since #20099 it binds a
  read-only cell argument's value anyway, and rakudo binds a fresh container. It is not the case
  for an `is raw` / `is rw` / sigilless parameter, a multi, a wrapped routine, or a builtin that
  inspects containers. **Which one the outer call reaches is known only when it binds, after
  the inner call has already returned.**

Deciding the outer callee at the inner call was rejected (orchestrator, 2026-12-03): an
argument expression can wrap or redefine that very callee before the outer call binds. That is
an optimization correct only under an incomplete analysis, which AGENTS.md's Gain/Risk rule
excludes.

So eliding the allocation for the call-argument shape needs the value to carry its debt
("this word owes a read-only Scalar") from the inner return to the outer bind. Something must
pay the debt wherever the value is used in a way that could observe a container. The decision
is where that debt lives.

## 2. Options

### Option T: an "owes a Scalar" NaN-box tag (the orchestrator's framing)

A new inline kind, `Kind::OwedScalar`, holds a small `Int` (the payload has 32 bits in bits
8..40). There are 83 kinds in use of the 104 encodable, so one more fits. A value that does not
fit inline (a big `Int`, a `Str`, any pointer kind) is never tagged: the cell is made as today.

- **Production.** `ReadonlyParamCell` produces the tag instead of a cell when the frame's call
  site is marked "direct positional argument" (a compile-time mark, as for value-only).
- **Value view.** `Value::view()` answers the inner `Int`, so the value-consuming code is
  transparent: arithmetic, comparison, `Str`, `say`, hashing, smartmatch and every native
  method.
- **Container-observing operations materialize the cell first**, through one function,
  `Value::pay_owed_scalar(self) -> Value`, at each of these sites:
  1. **binding:** every `:=` form (scalar, sigilless, attribute, element), and parameter binding
     in every binder (positional light, typed light, named, general `binding_signature`,
     closure entry, method fast binder, multi-candidate trial binds, TRIR entry, kernel entry);
  2. **storing:** an element store or push into an array or hash (a container store keeps the
     value, so it could pay or decontainerize; it must decide);
  3. **identity:** `.VAR`, `=:=`, `.WHICH` and `.WHERE` on a container, `VAR`-sensitive
     `.raku`/`.gist` (`$` prefix for an itemized list never applies to an `Int`, but the rule
     must be stated);
  4. **assignment:** the target of `=`, and every `ReadonlyKind` error path;
  5. **escaping:** a return (`Return`, the tail value, `return-rw`), taking a closure capture of
     the value, putting it into a `Capture`, a `Pair` value or a `Slip`, and passing it to any
     native routine whose signature is `is raw`;
  6. **crossing a boundary:** threads (`start`, `Promise`, channels), the precomp codec and
     serialization (`.raku` round-trip, `EVAL` source), and the GC's tracing.

  Every `is_container_ref()` test (373 call sites in 175 files today) must also either pay the
  debt or provably not care. A test that answers false for the tag silently treats it as a
  plain value, which loses the Scalar. That is the failure mode this ADR must rule out.
- **Soundness argument.** The tag is sound only if no path can observe a container without
  calling `pay_owed_scalar`. With 373 `is_container_ref` sites and 599 `ValueView::ContainerRef`
  matches, that cannot be shown by review. It would need a type-level guarantee:
  - for example, `Value::view()` panicking in debug builds on an unpaid tag at any site not on
    an allow-list;
  - or `is_container_ref()` answering true and every `ContainerRef` match arm going through a
    `cell()` accessor that pays.
- **Identity.** Two unpaid tags of the same `Int` are bit-identical words, so `=:=` must pay
  both (two fresh cells, False), matching rakudo.
- **GC.** The tag is an inline kind and owns nothing, so `Clone`/`Drop` are free and the
  collector never sees it. A paid cell is an ordinary `ContainerCell`.
- **Precomp.** A tag can only exist on the operand stack between two ops. It is never in a
  constant, a slot, or anything `precomp_codec` encodes. The codec must still reject it, rather
  than encode it as an `Int`, so that a missed payment is loud.

### Option S (chosen): a per-frame "owed Scalar" stack-slot bitset, scoped to direct call arguments

The debt lives beside the operand stack, not in the value, and it is confined to the one shape
that needs it.

1. **Compile time.** A `CallFunc` whose result is directly a positional argument of an
   enclosing plain `CallFunc` is marked with its argument index. The mark is another bit of the
   site's `StaticArgTypes` plus the slot offset; the arguments are evaluated left to right, so
   the offset is the stack depth.
2. **Inner call.** The positional light call path carries the mark into the callee's
   `RoutineFrame`, as the value-only mark does. `ReadonlyParamCell` in that frame's own code
   leaves the value bare and records "owes" for the stack slot it will occupy in the caller's
   frame record (a bitset over the outer call's argument window). **Every completion of a
   marked inner call site writes its bit, set or clear,** so the bit for that slot always
   describes the latest value there.
3. **Outer call.** `exec_call_func_site` is the single entry every `CallFunc` passes through.
   If the window has owed bits, it decides:
   - **leave the values bare** only when the call takes the positional light path into a
     routine whose parameter at each owed position is `ScalarParamBind::Itemize` or `Decont`
     (plain `$`). Those bind the value either way.
   - **otherwise pay in place first:** each owed slot gets its fresh read-only cell, so a
     multi, a wrapper, a builtin, a raw/rw/sigilless parameter, a named-argument call or an
     exception path sees exactly what it sees today.

   The bits are cleared at entry, whichever way it goes.
4. **Kernels and TRIR.** A kernel binds by value (D2 requires a plain `Int` argument) and takes
   a bare value as it does today. A TRIR entry binds by value too, but it is reached through its
   own route, which falls under the "otherwise pay" branch unless it is added to the first
   bullet.

**Soundness.**

- An owed value lives only in one argument slot of one statically known outer `CallFunc`.
  Nothing else reads that slot: later arguments push above it, and a nested expression cannot
  pop below its own base.
- The outer call is the slot's only consumer, and every way into it goes through
  `exec_call_func_site`, which pays by default. A route nobody thought of therefore gets the
  Scalar, not a bare value.
- A stale bit cannot mis-wrap a different value. The inner site rewrites its bit on every
  completion, and if the inner call throws instead, the outer call does not run for that
  evaluation. `.resume` after a resumable control continues the same argument evaluation, with
  the stack intact.
- The debt never escapes into a slot, a container, a closure, a thread or the precomp codec,
  because only the operand stack holds it.

**GC and precomp.** There is no new value kind and nothing for the collector or the codec. The
bitset is per-frame VM state in the call-frame subsystem, not an `Interpreter` field.

### Option N: do nothing more

Keep #20099's operator slice and accept the call-argument cost: `bench-tak` about +14% with the
JIT off. Its JIT-on row (`+1.24%`) is already within reach of A2's tuning. #20099's close
condition would then have to be relaxed by the maintainer.

## 3. Expected gain

`tak(12, 8, 4)` with the JIT off: 16.00M Ir at the merge base, 18.33M at #20099's operator
slice, which does not help `tak`.

Under S, the base cases reached through argument-position calls (three of every four calls)
make no cell. The tail `return tak(...)` inherits its caller frame's mark, and only the single
top-level call materializes. The remaining cost is the per-call mark propagation and the
owed-bit write at entry, a few Ir per call. The expected result is within ±1% of the merge
base, which is #20099's close condition.

Under T the gain is the same, with the tag's own payment checks spread over every
container-aware site.

## 4. Decision requested

Approve **S** for #20099's call-argument shape. **T** reaches the same rows, but its soundness
rests on auditing ~970 container-aware sites and keeping them audited. S confines the debt to
one stack slot and one entry point that pays by default. Alternatively, choose **N** and relax
#20099's close condition for `bench-tak`.

## 5. Consequences (if S is accepted)

- A `CallFunc` carries one more compile-time fact: its result's position in the enclosing call.
- `exec_call_func_site` gains an owed-bit check, one load when no bit is set.
- The light call path learns to keep owed arguments bare for by-value parameters only.
- Tests run every shape JIT-on, JIT-off and kernel-off, and compare against rakudo:
  - a raw, an rw and a sigilless parameter;
  - a multi;
  - a wrapped routine, including one wrapped by an argument expression of the very call;
  - a named-argument call;
  - a builtin;
  - an exception between the inner and the outer call;
  - a resumed warning.

## 6. Implementation notes (2026-12-03)

- The compile-time marks are two `StaticArgTypes` fact bits: `OWED_ARG_RESULT` on a producing
  `CallFunc` and `OWED_ARG_CONSUMER` on the enclosing one. The consumer's owed positions are a
  `u32` mask in `CompiledCode::owed_arg_masks`, keyed by op index and carried by the precomp
  codec. The argument compiler follows a positional argument with `ContainerizePair`, which
  the marking looks through. A call result can be a Pair, which that op would turn into a
  positional Pair, so the light path pays a Pair result at once.
- The per-frame record is `OwedArgs` (`src/runtime/frame_facts.rs`), saved and restored with the
  slot window. It is two words: a 32-position bitset with its stack base, and the owed body's
  `CompiledCode` address, whose bit 0 records that a bare parameter return was made.
- `return f(...)` marks `f`'s `CallFunc` as a producer, as §3 anticipated. The `Return`
  settles the owed value: it is still owed when the routine's own site is owed, bare to a
  value-only caller, and paid to any other caller.
- Suspension points pay every owed position at or above the frame base before the operand
  stack is saved: the parked-`await` arming and the lazy `gather` snapshot.
- Measured with `callgrind`, net instructions, against 649f5eb3a6: `bench-tak` +4.4% (it was
  +17.1% at the merge base), `bench-fib` +1.7% (+0.62% at the merge base), and both JIT-on rows
  unchanged. Most of what remains on `bench-tak` is the consumer's light-cache probe (about 150
  Ir, which the call itself repeats) and the record's save and restore on every frame. #20099's
  ±1% close condition is not met yet.
