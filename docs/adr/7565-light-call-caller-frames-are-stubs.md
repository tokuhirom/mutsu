# ADR-7565: A light call's caller frame is a stub until something reads it

- **Status**: Accepted
- **Issue**: [#7565](https://github.com/tokuhirom/mutsu/issues/7565) (`use Test` taxes every hot loop in the file)
- **Related**: [ADR-0035](0035-method-calls-observe-caller-frames.md) (method calls observe caller
  frames), #20514 (light calls record a caller frame), #21475 / #21514 / #21565 (earlier slices of
  #7565), #20594 (the same push measured on `bench-ripemd-rounds`)

## Context

Since #20514, every light call (`vm_call_light*`) pushes a full `CallFrameEntry` onto
`callframe_stack` (`push_light_call_caller_frame`) once `CALLER_FRAME_READ_SEEN` is latched. Without
that entry, a `callframe(N)` or `$CALLER::CALLER::x` in code the light routine calls skipped the
light call's frame and read one frame too far out. `use Test` latches it: `Test.rakumod` contains
`&CALLER::LEXICAL::(...)` and `CALLER::`. So does much of the ecosystem.

When no code reads deeper frames by name (`deep_caller_read_possible` and
`non_eval_reflective_possible` both clear), the entry is already "deferred" (#21475): the calling
frame's slot-only locals are copied only if `callframe(N)` builds its `.my`. But the push itself is
not deferred. On #7565's loop (two light calls per iteration; callgrind slope over 200→1000
iterations, JIT and GC off, profiling build) the two entries cost about 830 Ir per iteration after
#21565:

| part | Ir/iter |
| --- | ---: |
| `Env` clone and drop for the entry's `env` | ~340 |
| `push_caller_env_entry` self (building a ~250 B `CallFrameEntry`) | ~216 |
| memcpy of the entry into the `Vec` | ~230 |
| `caller_overlay_env`, `executing_source_file_sym`, the entry's drop | ~120 |

The whole `use Test` tax on that loop is ~2,230 Ir/iter (~5.3% of the floor), and the close
condition is 3%. No sequence of local trims reaches it. The entry has to stop being built on the
path where nothing reads it.

Who can read a deferred light entry? A reader of the *immediate* caller is never light-called
(`uses_callframe` forces the full path), and its own full call pushes the entry it reads. Deeper
by-name readers (`CALLER::CALLER::`, `CALLERS::`, `nqp::getlexcaller`) latch
`deep_caller_read_possible` / `non_eval_reflective_possible`, and then the entry is not deferred.
That leaves **`callframe(N)` / `callframe` walks** (`system_introspect::callframe_value` through
`effective_callframes`). They already synthesize entries for frameless routine frames from
`routine_stack`, but with an empty env and no code object.

## Decision

1. **On the deferred path, a light call pushes a `LightFrameStub`, not a `CallFrameEntry`.** It goes
   on a separate `light_frames: Vec<LightFrameStub>`. It records only what cannot be recovered
   later, about 40 bytes and no refcounted handle except the code frame:
   - `at`: `callframe_stack.len()` at the push, which is where the stub sits among the real entries;
   - `routine_depth`, `line`, `package`;
   - `frame`: the calling frame's `(CompiledCode address, slot base)`, already what
     `flush_deferred` uses;
   - `code`: the caller's `block_stack.last()` (`CodeFrame`, one refcount bump);
   - `env_depth`: the calling env's chain depth (`Env::depth`).

   The file is derived from `frame.0` when the stub is materialized. The non-deferred path (a deep
   reader is latched) is unchanged: it pushes the full entry with its slots flushed.

2. **The stub's env is recovered, not stored.** A light callee's env is the caller's env itself
   (frame reuse) or a `scoped_child` of it. Every env made later while the callee is still active
   descends from it, through block tiers and further light frames. The exception is a full call,
   whose callee env need not descend from its caller's, but a full call records its caller's env
   in its own entry. So when `effective_callframes` materializes the logical stack, it walks from
   newest to oldest with `probe = self.env`:
   - at a real entry `E`, `probe = E.env`;
   - at a stub `S`, its env is `probe`'s ancestor at chain depth `S.env_depth` (walk `parent`), and
     then `probe` becomes that env.

   That ancestor is the caller's env object itself, not a copy. A chain flattened at
   `MAX_OVERLAY_DEPTH` has no ancestor at that depth. Then the stub takes `probe` as it stands:
   the same names plus the callee's, which only `.my` of a frame at least 256 tiers deep could
   notice.

3. **Only the `callframe` walk materializes.** `effective_callframes` merges the stubs into its
   owned `Vec` at their `at` positions. Each stub becomes a `CallFrameEntry` with the recovered
   env, `flush_deferred: true` and `flushed_frame: Some(frame)`, so `.my` copies the slot-only
   locals exactly as a deferred entry does today. A stub claims its `routine_depth`, so the
   synthesized-from-`routine_stack` entry no longer stands in for it. Every other reader keeps
   reading `callframe_stack` as it is. That is already what they saw before #20514, and what a
   deferred entry was invisible to by construction.

4. **Pairing and recovery.** The light call pops its stub on every exit, at the same sites that
   pop the entry today. Panic and unwind recovery (`truncate_caller_env_stack`) takes a pair of
   depths, `(callframe_stack.len(), light_frames.len())`, captured at the same three run-loop
   boundaries, so stubs pushed past a boundary are discarded with the entries.

## Consequences

- A light call on the deferred path pays a ~40-byte push and pop. The expected gain on #7565's
  loop is most of the ~830 Ir/iter.
- `callframe(N)` from deep code pays the merge, O(r + c + s). It is already O(r + c) and is not
  on a hot path.
- The env a `callframe(N).my` shows for a light frame is the caller's env object, as today.
  Only the flattened-chain case above differs.
- Readers that index `callframe_stack` by depth (`CALLER::` stash, `$CALLER::x`, the
  caller-implicit binds, `nextwith` frame elimination, EVAL contexts) no longer see light frames
  on the deferred path. Each of them either reads the immediate caller of a full call, whose
  entry is real, or latches the non-deferred path. The suite (`t/`, the CALLER/callframe roast
  files) is the check, together with the existing `caller-lexical-through-light-frame-*` tests.

## Alternatives considered

- **Share one `Env` handle between the entry and the callee frame** (`Arc<Env>` in the entry,
  reused as the callee's `parent`). This removes the clone and drop (~340) but keeps the
  build-and-copy of a full entry (~450). Not enough for 3%, and it changes `Env`'s parent
  representation.
- **Make the stack an enum of full and light entries.** One `Vec`, but an element is as large as
  its largest variant, so the memcpy stays. Boxing the full variant moves an allocation onto
  every full call.
- **Drop the light entry and rely on `effective_callframes`' synthesis from `routine_stack`.**
  That is the pre-#20514 state. `callframe(N).my` of a light frame would be empty and `.code`
  would lose its object, which #20514 fixed.
- **Store the env in the stub.** This is the clone and drop this ADR exists to remove.

## Implementation notes

- The stub stores the file (`executing_source_file_sym` at the push, an interned `Symbol`) instead
  of deriving it from `frame.0` later, so no argument about the `CompiledCode`'s lifetime is
  needed. The routine frame is derived at materialization from `routine_stack[routine_depth - 1]`,
  which cannot change below the stub while it is on the stack.
- The stubs live in `CallFrameStack::light`, beside the entries. `CallFrameStack` derefs to the
  entries' `Vec`, so every existing reader of `callframe_stack` is unchanged.
- `MAX_OVERLAY_DEPTH` is 16, and a flatten restarts the depth count. A stub whose env was
  flattened away resolves to the env at its recorded depth in the new chain. That env reads
  through to the flattened base, so `.my` still sees every name the caller had.
- Measured on #7565's loop: the `use Test` tax went from 2,210 to 1,412 Ir/iter (5.29% → 3.38%).
