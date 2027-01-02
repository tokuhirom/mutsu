# Numbers made by `bless`, paths under a class derived from `IO::Spec`, and late lists

Found with the tests of Selkie (#26227):

- `Rat.bless(numerator => 3, denominator => 2)` was 0. The components given to the `bless` of a
  `Rat`, `FatRat`, `Complex` or `Pair`, or of a class derived from a number, now make its value, and
  a component with a role mixed in keeps it.
- A class derived from `IO::Spec::Unix` or `IO::Spec::Win32` passed as `:SPEC` is asked for `split`,
  `join`, `rel2abs`, `canonpath` and the others when it overrides them, and `$path.SPEC` names it.
- `List.from-iterator($iterator)` and `Seq.new($iterator).List` pull nothing until the list is read.
- A `next` or `last` in one `LEAVE` takes the block out even if another `LEAVE` of the block died,
  and a `leave` caught in a `LEAVE` no longer replaces the routine's `return`.
