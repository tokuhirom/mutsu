# Fix the name, trait and list regressions of the 2026-12-26 ecosystem sweep

Eight distributions that passed in v2.0.0 failed again on `main`. Their causes:

- **An imported type spelled like a core type** (`class Failure is export`,
  BDD::Behave) was taken for the core type by `my Failure @x`, by a typed
  attribute shared by the class and by a store from another scope: `Type check
  failed in assignment; expected Failure but got Failure`. The name now means
  the imported type wherever a type is checked.
- **A subset spelled like a native type that a `sub EXPORT` hands out under a
  computed key** (`my subset int8 of Int where ...`, Native::Overflow) declared
  native variables, which wrap instead of refusing a value.
- **A role mixed into a hash by a custom `is` trait** (Hash::LRU): binding the
  hash to another name lost its key type, the role's `STORE` got the internal
  key names of an object hash, and `(my %h{Any} is LRU = a => 1)` used as a
  value lost its contents. The second variable with the same trait died with
  `Unknown function: __mutsu_trait_mod_does_apply`.
- **A stub of a custom declarator** (`model Child { ... }`, Red) ran the HOW's
  `compose`. Only the definition is composed now.
- **A list-associative user operator** with a candidate for more than two
  operands (Range::SetOps) gets all operands of a reduction: `[(|)] 1..4,
  6..10, 3..7`.
- **A Slip bound to a sigilless parameter** (BinaryHeap) is iterated by `for`.
- **A private `my sub produce` of a module** (Lines::Containing) hides the
  builtin of that name in every routine of the module.
- **`.flat.grep` over a list whose elements are containers** (Path::Map) reads
  the `Seq` inside one.
- **A method called on an element with a `Seq` argument that is not read yet**
  (`@a[0].m($seq, $i)`, Red's projections) lost the container of an `is rw`
  argument beside it: `Parameter '$index' expects a writable container`.
- **A role mixed into a type's HOW** (`$type.HOW does role { ... }`, Red) made
  `$type.^join(...)` answer as the list method `join`, which refused its
  arguments.
