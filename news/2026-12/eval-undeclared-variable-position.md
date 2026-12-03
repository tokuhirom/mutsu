# An undeclared variable in EVAL reports where it is

An undeclared variable in an `EVAL`'d string was already rejected before anything ran, but its `X::Undeclared` had no position (#20012). It now has rakudo's:

```raku
try EVAL 'say "ran"; say $nope'; say $!.gist;
# ===SORRY!=== Error while compiling /home/me/EVAL_0
# Variable '$nope' is not declared. ...
# at /home/me/EVAL_0:1
# ------> say "ran"; say <HERE>$nope
```

The CHECK-time scan that finds the variable does not track positions. So `validate_and_run_eval_unit` places the error at the name's first use in the EVAL'd text: the `line`, the `pre`/`post` excerpt (the shared `prepost_of_pos`), and `is-compile-time`. It is a parse-time error in rakudo, so the unit is named joined onto `$*CWD`, the way `builtin_eval` already names an EVAL's other parse errors. Its `.gist` is the compile-time report (#19994).

The "Did you mean" suggestions still differ from rakudo's, which also offer routines and types (#20056).
