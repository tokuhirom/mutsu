# Concurrency classes check their arguments, and a failed channel ends `react`

`react { whenever $channel { } }` ended silently when the channel was closed
with `.fail`; it now dies with the reason, or hands it to a `QUIT` phaser.

`Semaphore.new(-1)`, `Promise.in("x")`, `Promise.in(NaN)`, `$supply.tap(5)`,
`Thread.start(5)` (which never returned), `Supplier.emit(1, 2)` and similar
calls fail as in Rakudo. `Promise.start` passes its further arguments to the
block, `ThreadPoolScheduler.new(max_threads => 2)` keeps the number, and
`Supply.repeated` works over a `supply` block.

Also:

- A statement modifier in a list with semicolons gives its value without an
  extra list: `(0; $_ for 1..3; 9)` is `(0, (1, 2, 3), 9)`.
- Missing elements in a slice such as `@a[0;0,1]` of a typed array are the
  type of the array.
- `Int .. $x` is refused for a number `$x` of a class of the program, as it is
  for a built-in one.
