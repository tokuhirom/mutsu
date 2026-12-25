# `.map` and `.grep` of a hyper or race sequence run when they are read

`(1, 2).hyper.map({ … })` ran its block at the call. As in Rakudo, and as the
`.map` of a `Seq` does, it now runs the block when the result is read, so the
block sees the dynamic variables of the reader, and a block that dies does so
there:

```raku
my $*A = 1;
sub mk { my $*A = 7; (1, 2).hyper.map({ $*A }) }
say mk().List;                 # (1 1), was (7 7)
```

A hyper or race sequence is also always true, however many elements it holds:
it has the `Bool` of `Mu`.

Three related fixes for a plain `Seq` whose `.map` has not run yet:

- The last statement of a program is sunk when it is an `if`, `unless`, `with`
  or `given`, so `@a.map({ .say }) if $verbose` at the end runs its block. An
  unhandled `Failure` there is thrown.
- `[+] 1, @a.map(…)`, `-@a.map(…)` and `(0, @a.map(…)).sum` count its elements
  instead of reading 0.
- `sub f(List() $x)` and `sub f(Array() $x)` receive its elements instead of an
  empty list.
