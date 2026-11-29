# ADR-19399: A construction kernel per class shape and named-argument key set

- **Status**: Accepted (maintainer decision 2026-11-29, review delegated to the campaign orchestrator)
- **Issue**: [#19399](https://github.com/tokuhirom/mutsu/issues/19399) (constructor lane of campaign
  [#19293](https://github.com/tokuhirom/mutsu/issues/19293))
- **Related**: [ADR-0121](0121-instance-attributes-live-in-per-class-slots.md) (per-class slots and
  the ctor lane), [ADR-19315](19315-speculative-optimization-with-deopt.md) (no
  deopt; memoized checks instead), [ADR-18393](18393-slot-frame-without-env-overlay.md) (its parity
  set gates this change).

## 1. Context

A construction (`Class.new(name => value, ...)`, or `self.bless(...)` from a user `new`) walked
every attribute of the class on every call, asking per attribute whether a named argument provides
it, which initializer it has, whether it seeds or inits, whether it needs a type check or a fresh
container, and then looking the arguments up by name. bench-ctor's 21-attribute class spent about
29.5k instructions of a 162k-instruction construction in that walk (callgrind), with a further
~10k of probes around it; bench-class's 3-attribute `Dog.new(...)` cost 16.3k. The class shape is
already memoized in `NativeCtorPlan`, but each construction still re-derived the per-attribute
answers from it.

For a plain class every one of those answers is a function of the class shape and of the
argument **keys**: the values only decide per-value questions (a `Nil` reset, a type match, a
lazy list).

## 2. Decision

`runtime/ctor_kernel.rs` adds a **construction kernel**: per class shape (the `NativeCtorPlan`,
which every class-shape mutation and registry-generation bump already drops) and per named-argument
key set (in any order: a `|%_` spread passes the keys in hash order, which differs per call),
one memoized plan:

- a **template** `AttrMap` holding every attribute no argument provides, already seeded (type
  objects, literal defaults, memoized seed defaults), with the same seed/init bits the general
  constructors give them;
- the attributes each instance gets a **fresh** empty `Array`/`Hash` for;
- one **step per argument**: the slot it fills and its sigil coercion, or *skip* for a name that is
  not a buildable attribute (BUILDALL drops it).

The kernels live in the plan (`NativeCtorPlan::ctor_kernels`, at most 8 key sets per class,
a refused set remembered as such), so their invalidation is the plan's.

Both constructors try the kernel first: the native default constructor
(`try_native_default_construct`, after its eligibility gate) and `bless`
(`dispatch_bless_unallocated`, for a type-object target). A replay clones the template, writes the
provided values, makes the instance and runs the class's TWEAK steps through the same
`run_tweak_phase` the general paths call.

### 2.1 Soundness: a miss falls back with nothing mutated

- **Class level** (once per plan, `ctor_kernel_class_ok`): no BUILD, no build override, no user
  BUILDALL/POPULATE, no custom `bless`, no `is default`/`is Type`/shape/`where`/subset/smiley
  attribute, no binding attribute, no alias attribute, a fully known attribute set, a
  user-declared class whose MRO is user classes plus `Any`/`Mu` (so no payload seeder, container
  storage or REPR applies), not uninstantiable, no replaced BUILDPLAN, not a role pun.
- **Shape level** (once per key set): no repeated key, no typed aggregate, no coercion or
  native or parameterized type on a provided attribute, every initializer absent / an inert
  literal / a memoized seed, every required attribute provided.
- **Value level** (per call, before anything is written, `ctor_kernel_accepts_values`): no
  Proxy, no `Nil`, Seq, lazy list or Junction for a `$` attribute, an `Array` for `@`, a `Hash`
  for `%`, and a typed `$` attribute's nominal type matches. A refusal returns before the template
  is cloned, so the general path runs on the untouched arguments.
- A program that declares any attribute `does`/container mixin takes the general path (one check
  per call).

Type, required and default semantics are the general constructors': a value failing its type, a
`Nil`, an unprovided required attribute and every non-literal initializer all reach the general
path, which raises or computes exactly as before.

## 3. Consequences

- A construction of a plain class costs a key-set match, a template clone and one coerced
  write per argument instead of the per-attribute walk.
- The kernel is a memo **in front of** the constructors, not a second constructor: every shape it
  declines is the old path, unchanged.
- The Pairs a call site builds are still materialized; reading `name => value` straight off the
  stack into the kernel (no Pair allocation) is a follow-up for classes without TWEAK/BUILD.

## 4. Alternatives considered

- **Shaving the walk** (one probe at a time): rejected by the campaign's arithmetic: bench-ctor
  needs ~2x, and the walk's cost is its breadth, not any one probe.
- **A per-call-site cache in the VM**: rejected; the answers are class-shape facts, and the plan
  is where class-shape facts and their invalidation already live, so every call site of a class
  shares one kernel.
- **Covering BUILD classes**: deferred; a BUILD owns the named-argument mapping of its layer and
  defers initializers, which the template cannot express without modelling the build phase.
