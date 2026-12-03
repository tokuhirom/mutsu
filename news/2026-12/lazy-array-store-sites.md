# More `@` stores keep a lazy list as the array's tail

ADR-19760 S2 continues. Several `@` store sites still put the lazy list itself into the variable, as an array-context `LazyList`:

- `our @A = 1..*`
- a module-scope `@` global
- `my @a = |(1..*)` through a global
- `@`-attribute initializers

They all go through one helper, `lazy_array_value`. That helper now builds an `Array` whose lazy tail is the list. The variable's `is default(...)` and element type stay on the array.

Two kinds of store keep their old shape:

- A binding (`my @i := (lazy 1,).cache`) keeps the list it is given.
- A store from a closure of a list that is not lazy is eager again. `@rv = $obj.WALK(...).quiet.invoke(...)` inside `lives-ok { ... }` used to leave `@rv` lazy, so the failure it caught was thrown again when the array was read.
