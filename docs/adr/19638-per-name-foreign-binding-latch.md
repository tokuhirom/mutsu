# ADR-19638: A per-name latch records whether any env ever bound a name to something other than its own type object

- **Status**: Proposed (2026-11-29; awaiting the maintainer's approval)
- **Issue**: [#19638](https://github.com/tokuhirom/mutsu/issues/19638), under
  [#19537](https://github.com/tokuhirom/mutsu/issues/19537) (`bench-class@section+jit`)
- **Related**:
  - [ADR-0121](0121-instance-attributes-live-in-per-class-slots.md) D3: the `GetBareWord` site memo.
  - [ADR-12814](12814-concurrency-memory-safety-follows-rakudo.md): what a racing program may observe.
  - ADR-19613 / PR #19614: the frame-slot `given` topic. It removes the `GetGlobal` share this
    ADR was first asked to cover (see §4).

## 1. Context

A `GetBareWord` memo hit (`push_bare_word_memo_hit`, `src/vm/vm_bareword_memo_hit.rs`) serves a
type object such as `Dog` from the site memo only after it re-proves that the env does not
shadow the name. `env_leaves_type_name_as` does that with two full `Env::get_sym` chain walks:

- one for the name, which must be absent or bound to the type object itself;
- one for its `&term:<name>` key, which must be absent.

The memo cannot record that answer, because the env changes without a registry write: a `my \Dog`,
an import, an `EVAL`, a closure capture or a different caller chain can each supply a binding.

On `bench-class` the memo-hit share is 6.0M Ir out of ~166M, about 690 Ir per hit. The two walks
are 2.7M of that, and they run through `walk_with_fallback` because the frames carry a static
link. No cheap, sound signal says "no env could bind this name to anything else".

The env-write-generation idea from the #19537 handover (a counter bumped by every env writer)
would give one. It costs a store on every env write, it has to be compared per tier or per chain,
and a chain built *before* the memo was taken can still hold a shadowing binding without any write
after it. Entering a different caller frame, for example, changes the answer without a write.

## 2. Decision

### D1. One monotonic bit per symbol

A new runtime bit in the symbol flag table, `flags::FOREIGN_BINDING`, means: some env tier or
base tier in this process has held this key bound to a value that is not `Package(key)`, the
key's own type object. It joins `EVER_ENV_KEY` and `EVER_TIER_KEY` as a monotonic latch, never
cleared and process-wide. A clear bit proves that **every** env lookup of the key, on any chain,
in any thread, answers either nothing or the key's own type object. Nothing has ever put any
other value under that key.

Where the table cannot hold the symbol (an id beyond `FLAG_TABLE`), the bit reads as set.
Routine-owned names (`_`, `/`, `!`) and the core enum constants built lazily by the base tiers
(`flags::BUILTIN_ENUM_CONST`) also read as set: their values do not come from a stored entry.

### D2. Set at the closed set of value writers

`env_tier::Tier`'s map is private, so its mutators are the complete list of ways a value enters
an env tier. Capture layers and folded captures are `Tier`s too. Each mutator latches the bit
before the value becomes visible:

- `Tier::new` and `Tier::insert`, and `Env::rebind_sym`'s in-place store, through the existing
  per-entry hook `note_alias_entry`. That hook becomes `note_entry` and tests the value. The flag
  word is already loaded there, so a key whose bit is set pays one bit test per write.
- `Tier::get_mut`, `Tier::retain` and `Tier::values_mut` hand out `&mut Value`, so the value that
  will be stored is unknown. They latch the key (`get_mut`) or every key they expose, whatever
  the value. This is conservative; it never misses a write.
- The two base tiers (`set_global_base`, `Env::set_dyn_base`) latch every key they store.

The bit is set (a relaxed `fetch_or`) *before* the map write. A thread that can see the binding
reached it through the synchronisation that published the env (a thread spawn, a lock, an `Arc`
handed over). That synchronisation also carries the earlier store of the bit, so such a thread
sees the bit too. A program that races on one env without synchronisation gets ADR-12814's
guarantee: memory safety, not a consistent answer.

### D3. First reader: the bareword memo hit

`env_leaves_type_name_as(name, resolved)` skips its name walk while `name`'s bit is clear. The
`&term:<name>` probe asks `symbol::maybe_env_key` first, which is already a proof of absence when
no env has ever held that key. In every other case the code walks exactly as today.

## 3. Consequences

- A `bench-class` memo hit loses both walks: about 300 Ir per hit, about 2.7M Ir per workload.
- Env writes pay one bit test on a word they already load. Only the first non-type-object write
  under each key pays the `fetch_or`.
- The bit only ever errs towards "set". A set bit costs the walk the memo hit runs today, so a
  wrong set bit can only make a memo hit slower, never wrong. A missed latch would be a wrong
  answer, and that is what D2's private-map argument and the debug assertion rule out.
- A debug assertion in `env_leaves_type_name_as` cross-checks the latch answer against the walk.
  Every debug-build test run then checks the D2 invariant.
- The bit is about values, not about the key set, so a removal or a tombstone never needs to touch
  it. Removing a key can only turn "bound" into "absent", and both satisfy the clear-bit proof.

## 4. Alternatives

- **An env write generation** (a counter bumped by every writer, a memo keyed by it). It does not
  cover a chain that already held a shadowing binding before the memo was taken, it taxes every
  env write with a store, and a hit still has to prove that the chain is the same chain.
  Rejected.
- **A generation for `GetGlobal` value reads.** A count on `bench-json-fast-encode` found its
  44.6k `GetGlobal`s per workload are all `$_` reads. ADR-19613 turns the `given`/`with` ones
  (36.7k) into slot reads, and the `for` implicit topic (7.8k) belongs with that design. A value
  memo would be dead once those land. Not pursued.
- **Recording the answer on the bareword site per chain** (the env's address). An env is cloned
  and rebuilt per call, so the address never repeats. Rejected.

## 5. Open questions

- Other "is this name bound to anything but X in any env" probes could read the same bit, for
  example `env_binds_name_to` for lexical types and the enum arm of the memo hit. Each needs its
  own proof that the bit's meaning covers the question.
