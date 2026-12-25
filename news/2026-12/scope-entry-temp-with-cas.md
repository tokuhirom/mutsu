# `temp`, `let`, `with` and `cas` reach variables named through a pseudo-package

`temp` and `let` now save whatever container their operand answers. Before, an
operand that was not spelled as a variable threw `X::Localizer::NoContainer`:

```raku
my $y = 5;
{ temp OUTER::<$y> = 6; say $y }      # 6
say $y;                               # 5
{ temp $::('y') = 7; say $y }         # 7

sub place is rw { $y }
{ temp place() = 8; say $y }          # 8
say $y;                               # 5
```

- `temp` of an `is rw` parameter, and of an `@` or `%` parameter, restores the
  caller's variable.
- `temp` over a variable bound to a value (`my $c := 5; temp $c = 6`) throws
  `X::Localizer::NoContainer`.
- The topic of `with OUTER::<$y> { ... }`, `with CALLER::<$x>`,
  `with DYNAMIC::<$*x>` is the variable, so a write to `$_` changes it.
- `cas` takes `OUTER::<$y>`, `CALLER::<$x>`, `$::($name)` and a call of an
  `is rw` routine.
- `DYNAMIC::<$x> := v` binds the `is dynamic` variable from 6.e on, and is
  refused before.
