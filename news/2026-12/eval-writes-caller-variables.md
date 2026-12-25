# Code in an EVAL can write the variables around it

- `my $s = 1; EVAL 'my class P { method m { $s = 5 } }; P.m'` left `$s` at 1. A
  method, a multi, an attribute default and an `augment`ed method that an
  `EVAL` declares now write the caller's variable, also when they are called
  after the `EVAL`.
- A plain assignment in an `EVAL` inside a module or class (`module M { my $s;
  EVAL '$s = 5' }`), or after `unit package P;` in the `EVAL`, wrote a package
  variable `$M::s` instead of the lexical.
