# A sub with a return type is `Sub+{Callable[T]}` for `.WHAT` too

Rakudo mixes `Callable[T]` into a `Sub` declared `--> T`. mutsu already reported
`&g.^name` as `Sub+{Callable[Int]}`, but `&g.WHAT` answered the plain `Sub` type
object, so the two disagreed.

`.WHAT` now builds the composition the way `Sub but Callable[T]` does, and returns
that composition's cached type object (ADR-0060). As a result:

- two subs with the same return type share one type object;
- `Sub but Callable[Int]` and `(sub { } but Callable[Int]).WHAT` are that same object;
- its `.^mro` starts at `Sub+{Callable[Int]}`.

`T` is what `.returns` answers, so a constant return (`--> 42`) composes `Callable[Int]`.
`.^name` now names the composition too; before, it printed `Callable[42]`.

Two smartmatches failed and now hold:

- **`~~ Callable[T]` on a mixin.** `&g.WHAT ~~ Callable[Int]` and
  `(sub { } but Callable[Int]) ~~ Callable[Int]` were False. The `Callable[T]`
  constraint now reads the composition's type arguments, as it already did for a
  user parametric role.
- **A smiley in a type argument.** `R[Int:D]` and `R[Int:U]` are now `R[Int]`.
  `R[Int]` is still not `R[Int:D]`.
