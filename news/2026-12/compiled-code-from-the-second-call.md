# Compiled code runs from the second call in a new test mode, and the bugs it found

`MUTSU_SPEC_EAGER=1` compiles a method, sub or block for its types after its
first call instead of its 200th, lowers it to native code two runs later, and
compiles a loop after its first iteration. Tests call a routine a few times, so
they never reached that code. Running all of `t/` and the roast suite this way
found these, each of which gave a wrong result only after a routine or a loop
had run often enough:

- `my $k` in the body of a `for` over 16 or more plain integers or strings
  stayed visible to a later `EVAL '$k'`, and hid an outer variable from it.
- `my Str $o; for 1..16 { my Int $o = 1 }` died with a type error: the body's
  variable was checked against the outer one's type.
- `while (my $x = f) < 3 { }` left `$x` undefined when the condition was false
  at once and the loop had been long before. `&&` and `||` around such a
  declaration left 0 in a variable that was never reached.
- In a program with `EVAL $code, context => CALLER::CALLER::` somewhere (the
  spec suite's `Test::Util` has it), `while my $x = f { }` gave `$x` the value of
  an outer `$x` after the loop, from the 16th run of the loop.
- In a class that is a `List` or does `Iterable`, a method `{ my $x = self; $x }`
  answered a list to spread instead of one item, and a method `{ self }` called on
  a variable answered one item instead of the object.

mutsu 2.1.0 has the first four, 2.0.0 the first one.
