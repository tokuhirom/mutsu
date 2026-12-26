# Every kind of wrapped routine shows its role

- A wrapped anonymous regex, accessor, multi method or built-in method is a `Regex+{Routine::Wrapped}` or `Method+{Routine::Wrapped}`, as in Rakudo. The candidates of a wrapped multi method stay plain.
- `.WRAPPERS` of a wrapped routine lists its wrappers, the outermost first, and then the routine itself.
- `A.^lookup('x') does R` on an accessor, a multi method or a built-in method is seen by later lookups.
- A `my sub` in a loop body starts each round without the roles and wrappers of the last one.
- `<y={ &h }>` and `<y=@(&h, 'q')>` with a wrapped regex `&h` call its wrapper.
- A method object of a built-in multi method is a dispatcher, and its candidates are `Method`s.
