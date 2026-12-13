# A user `is Mix` subclass constructs, combines and refines like rakudo's

Clifford's `class MultiVector is Mix` exposed five gaps, all fixed together:

- A user `new` that defers with `callwith` to a `Set`/`Bag`/`Mix` (or mutable)
  ancestor now reaches that type's constructor; the QuantHash types were
  missing from the list of built-ins whose `new` takes positionals.
- `new-from-pairs` works on a QuantHash subclass (the base type builds the
  storage, and the instance is created around it without running a
  constructor, as rakudo's `nqp::create(self)` does) and on an instance
  (`mix(...).new-from-pairs(...)`, `self.new-from-pairs: ...`).
- A bare regex `where` clause (`multi method new(Str $ where /^(\d)/)`) sets the
  chosen multi candidate's `$/`, as `where m/.../` already did.
- A set operator keeps a QuantHash subclass on its left as the result type
  whenever the result stays at the left operand's level, for every operator
  (`M (.) mix(...)` is an `M`; a `Set` subclass's `(+)` promotes to a plain
  `Bag`), matching rakudo.
- `subset BasisBlade of ::?CLASS` in a class body refines that class instead of
  a type named `?CLASS`.

Clifford's `t/axioms.t` now runs; `t/metric.t` and `t/rosetta-code.t` stop at
the same point rakudo does (#21554).
