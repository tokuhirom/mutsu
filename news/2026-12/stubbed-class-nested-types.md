# Types inside a stubbed class are found, and `self<k> = v` in a nested sub is kept

- A class that a body first stubs (`my class A {...}`) and then defines is one
  type, also for the types it declares: a method that names a nested `my class`
  no longer dies with "Could not find symbol". This includes modules that are
  loaded from inside a routine. (#24425)
- `self<k> = v`, `self[i] += v` and the like in a sub, block or thread nested in
  a method store into the invocant of a class that is a `Hash` or an `Array`.
  They were lost before. (#24425)
- An attribute that a trait on a `proto method` adds to the class stays in the
  class. (#24419)
