# `CArray[Str]` stores run about nine times faster

The Raku-Application-Benchmarks `Trie-creation-native` benchmark (#21074)
spends most of its time filling a fresh `CArray[Str]` per word through
upstream NativeCall's `TypedCArray` role. Building and filling those arrays
for 10,000 dictionary words took 13.2 s on mutsu, against 0.30 s on rakudo.
It now takes 1.5 s. The changes are general; none is specific to NativeCall:

- **A mixin type object's instances are its composed class.** `CArray[Str]` is
  `CArray.^mixin(TypedCArray[Str])` renamed by `^set_name`, and
  `CArray[Str].new` is `nqp::create(self)`. `nqp::create` on a mixin type
  object composed the role onto every new instance, so each one dispatched its
  methods through the per-value mixin path, about 30 times slower than a class
  method call. A role parameterized only by type objects now composes into a
  registered class at `^mixin` time, as `class C does R[Str]` does, and
  `nqp::create` allocates that class. The instance's `.WHAT` is still `===` to
  the renamed type object.
- **A slurpy `postcircumfix:<[ ]>` no longer intercepts an assignment.** The
  assignment form needs a candidate that takes the assigned value in a
  positional parameter of its own. NativeCall's slice reader
  `(CArray:D \array, *@pos)` ranked as one, so the store went through the
  slurpy candidate. In rakudo, CORE's assignment form outranks it and stores
  through `ASSIGN-POS`. mutsu now skips that per-store resolution entirely when
  no candidate anywhere in the program could be an assignment form.
- **Class-body statics adopt their tier.** A method composed from a role
  declared inside a class body wrote the role bindings first and then inserted
  every class-body static on every call. The statics now go into the method's
  fresh frame first, which adopts the class's pre-built tier in O(1). The role
  bindings follow and still take precedence, as rakudo's scoping requires.
- **A type alias to a mixin type object stays nominal.** Dispatch treated any
  binding that was not a plain package as a definite value. So a candidate
  typed `CArray:D` kept its multi out of the type-keyed dispatch program, and
  every call re-ranked the candidates.

- **A straight-line multi winner on a class runs without a method frame.**
  The by-value mixin path already ran a role method whose body is only local
  reads and `nqp::` ops (`nqp::bindpos(self, $pos, nqp::decont(value))`)
  without building a method frame (#16215). Now that `CArray[T]` instances
  are class instances, the class path does the same. The lane also accepts an
  untyped sigilless parameter such as `\value`. A subscript assignment that
  hands the store to the class's own `ASSIGN-POS` asks the lane directly, with
  the verdict memoized by class, method and argument types. It skips the
  general method funnel's by-name probes, which cost more than the store.
- **A new composed `CArray` reads its recorded array type.** It no longer
  re-resolves the role candidate on every allocation to find the element type.

The benchmark's 100,000-word creation went from 55.4 s to 38.0 s; rakudo
takes 1.3 s. The remaining per-word costs are the `--> CArray[Str]` return
type check, argument binding and the method funnel behind the other calls.
