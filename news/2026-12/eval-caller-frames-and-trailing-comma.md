# `CALLER::` through an `EVAL`, and a comma at the end of a statement

Code an `EVAL` string calls saw the variables of the scope that called `EVAL`
as its `CALLER::`. The caller is the evaluated unit, which has none of them:

```raku
my $d is dynamic = 42;
sub n { CALLER::<$d> // 'none' }
say EVAL 'n()';                         # none (was 42)
say EVAL 'my $d is dynamic = 7; n()';   # 7
```

`EVAL $s` also has one frame fewer than `$s.EVAL` and `EVALFILE` now, so the
calling scope is `CALLER::CALLER::` from the string's own mainline.

A trailing comma makes a one-element List at the end of the source, before a
statement modifier and after a declaration too:

```raku
say (EVAL '1,').raku;             # (1,)
sub f { my $x = 5, }; say f;      # (5)
```

A dynamic variable the string declares (`EVAL 'my $*x = 7'`) no longer
replaces the caller's `$*x` after the `EVAL`.

`CALLER::<@x>`, `CALLER::<%x>` and `CALLERS::<@x>` find arrays and hashes, where
they read `Nil` before. `CALLER::<$x> = 5` refuses a variable that is not
dynamic, as `$CALLER::x = 5` does, and one the calling frame does not have.
`CALLERS::<$x>` also sees the scopes around the calling routine.
