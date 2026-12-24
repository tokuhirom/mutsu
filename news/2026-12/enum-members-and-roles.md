# Enums compose, count and introspect as in Rakudo

- A class, a role or a value can do an enum: `class C does Day { }` has a
  `$.Day` attribute that `.new` sets and one method per member, and `5 but Day`
  is an `Int+{Day}`.
- A member may be a `Bool` (`enum Me (:!Lies, :Truth)`), and members without a
  value go on from the last one with `.succ`, a string or a `Rat` too. Members
  of different types are refused with the names of the types.
- A range between members has their values: `(Sun..Tue).list` is `(0 1 2)`.
- `Mon.can('key')[0](Mon)`, `Day.^methods` and `Bool.^enum_values` answer.
- Two enums in an `EVAL` may have a member of the same name. Only the use of the
  bare name dies, with an `X::PoisonedAlias`.
