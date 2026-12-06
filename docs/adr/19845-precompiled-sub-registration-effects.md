# ADR-19845: Replay validated sub-registration effects from a precompiled module

- **Status**: Proposed
- Date: 2026-12-06
- Deciders: tokuhirom
- Addresses: [#19845](https://github.com/tokuhirom/mutsu/issues/19845)
- Proposes to supersede: [ADR-12026 §2.3](12026-precomp-hit-loads-from-facts-and-decodes-lazily.md#23-registration-stays-executed-code-and-becomes-cheap)

## Context

ADR-12026 kept every `RegisterSub` execution on a precompiled-module hit. It
rejected a registry delta because registration reads the importer's state and
can run a user-defined trait. That objection still applies to an unconditional
snapshot of the registry. It does not require every *static* declaration to
repeat its derivation on every load.

After ADR-12026's registration reductions, #19845 measured 122 `RegisterSub`
executions while loading `Test` from a warm compiled cache. Together they cost
7.3M callgrind instructions, of which `register_sub_decl_with_metadata` costs
4.50M and export handling roughly 1.5M. Reaching the issue's 1.5M ceiling
requires a reduction of at least 4.9 times. More isolated string, signature or
lookup cuts cannot supply that multiple. The registration result needs a
representation that can be applied without deriving it again.

An exact-object reuse of a static multi's hoisted candidate at its
source-order twin (the first slice of #19845) reduced this cost from 7.23M to
6.44M instructions. It removes derivation on the duplicate pass when the
installed candidate survives, but still derives the hoisted candidate and
repeats export handling. Its remaining cost confirms that in-process twin
reuse alone cannot meet the ceiling.

The compiled entry already has the declaration plans, routine-body handles,
source identity and load facts. Registration still reads mutable state:
package and unit identity, pre-existing functions and protos, import aliases,
type aliases, lexical values, export tags, hoisting state and user trait
handlers. A cached effect is correct only when the reads that selected it have
the same answers on this load. Source hashes alone do not establish that.

## Proposed decision

### One effect application path

Split an eligible sub registration into **selection** and **application**.
Selection runs the current declaration rules and produces an ordered set of
typed effects. Application is the sole writer for those effects on both a
fresh registration and a cache hit. An effect refers to a declaration-plan
index and candidate slot, never to an `Arc` address, process-local callable
id, `FunctionTable` version or serialized `Value` containing a container.
Application constructs a fresh per-load routine identity and obtains its lazy
compiled body from the decoded `CompiledFns` table.

The effect set contains the actual registry keys and multi-family order,
export aliases and tags, lexical or package publication, callable-id and
hoisting announcements, and the invalidations those writes require. The
existing mutation routines are moved behind this application boundary, not
copied into a second cache-only implementation. A generated effect set is
applied in the declaration's source position; effects from later declarations
must not become visible before intervening statements, `use`s or `BEGIN`s.
During migration, a declaration whose path still writes any relevant state
outside the application boundary is ineligible. An unsupported write cannot
be ignored just because a common test does not observe it.

### Sound eligibility and guards

A declaration is replayable only when its registration performs no Raku call,
dynamic-name evaluation or lexical capture whose value changes per load. An
ineligible declaration executes the existing registration path in source
order. This classification applies per declaration, so one dynamic trait does
not disable unrelated static declarations in the module.

During the recording run, the same compiled-code entry watch used by
ADR-18012 marks a registration that enters another compiled routine, method
or JIT body as ineligible. The watch closes the gap between the static trait
classification and user code reached through a dispatcher or an override.
Special declaration hooks that call a routine directly, such as the
`MONKEY-SEE-NO-EVAL` name, remain ineligible even if their result is constant
in one run.

For each eligible effect set, record every load-time question selection asked,
including the current package and unit, export suppression, relevant existing
single/multi/proto keys, import and operator aliases, type-name resolution,
lexical `&name` conflicts and the module-load stack. Replay re-asks the same
questions immediately before applying the effects. Any different answer
executes the ordinary registration. The recorder must cover reads through a
single registration context interface; a direct read of an unrecorded mutable
registry or environment field from selection is disallowed by a source guard.
This makes fallback a correctness boundary rather than an optimistic guess.

The compiled entry is written before its mainline runs. The effects learned
from that run therefore live in a separate sidecar, as ADR-18012's BEGIN log
does. The sidecar is bound to the compiled entry's checksum and interpreter
version; a recompile invalidates it. It uses the same private cache directory,
`private_files` read/write rules, bounded bincode decoding and an integrity
checksum. A damaged or mismatched sidecar is a miss. It contains neither
executable source text nor a path that changes module resolution. No effect
replay occurs on an analysis-only path.

### Verification

The first implementation must compare replay-on and replay-off output over
cold and warm loads, including an importer that has a colliding routine,
custom `trait_mod:<is>`, typed multi families, `is export` tags, lexical
shadowing and repeated loads in one process. `MUTSU_PRECOMP_VERIFY=1` must
continue to verify the compiled section; it additionally checks the recorded
effect shape against fresh selection where selection has no Raku side effect.
The test suite and roast whitelist run with replay enabled and disabled.
`MUTSU_REGISTRATION_REPLAY=0` disables effect recording and replay for a
same-binary A/B run without changing the compiled cache behavior.

The performance verdict is a warm-cache callgrind run on a non-incremental
release build, paired against current `main` and with the first run after each
build discarded. The acceptance metric is the inclusive cost of
`exec_register_sub_op_in_registry` plus its replay replacement under
`mutsu -e 'use Test'`; moving work to a differently named function does not
meet the 1.5M target.

## Consequences

- A hit still performs ordered registry writes and obtains fresh identities,
  so it preserves dispatch-cache versioning and per-load callable identity.
- The cache gains a sidecar bound to the compiled entry. A miss or a failed
  guard costs extra validation before ordinary registration; the
  implementation must measure that cost.
- A new registration side effect must be represented in the application path
  or make the declaration ineligible. The source guard and replay parity tests
  make an omitted effect visible during development.
- ADR-12026's rejection of an unconditional registry snapshot remains sound;
  this proposal replaces it with guarded, typed effects at each declaration
  position. Its registration-precompute optimizations remain useful on misses.

## Alternatives

- **Snapshot the whole interpreter after loading a module.** Rejected: it
  captures unrelated importer state, process-local identities and runtime
  objects that cannot be safely serialized.
- **Replay raw `FunctionTable` maps.** Rejected: map versions and `Arc` pointers
  are process-local, and applying the final map at unit entry changes source
  order.
- **Keep optimizing each registration probe.** Useful for misses but unable
  to provide the 4.9-times reduction #19845 requires on the warm path.

## Open questions for the implementation

- Whether the sidecar should group effects by declaration site or by a
  contiguous run of eligible sites. The measured validation and decode cost
  decides.
- Which module declarations become eligible first. The initial slice should
  cover the common static single and multi cases in `Test`, then use the
  recording guard to expand without guessing about trait behavior.
- Whether export alias application should batch adjacent keys. It must keep
  the same declaration-order visibility and `FunctionTable` version semantics.
