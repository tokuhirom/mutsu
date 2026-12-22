# 75 more constructs rakudo parses (#22962, part 2)

More of the constructs kfly8 listed in #22962 (Rakudo 2026.11 parses them,
`mutsu-syntax` rejected them) now parse:

- The `R`, `Z` and `X` metaoperators over any core infix (`Z<=>`, `Z&`,
  `Z=~=`, `Z≡`, `Z⊂`, `R<=>`) and over a hyper infix (`R»+«`, `Z»+«`);
  `(LIST) X= ...` and `(LIST) Z= ...` assign through the list.
- Any core infix in brackets (`1 [&&] 2`, `1 [..] 3`, `1 [=>] 2`, `1 [×] 2`,
  `1 [»+«] 2`) and as a reduction (`[=~=]`, `[^...]`, `[⩵]`); `$a [%]= 2`,
  `$a [&]= 2` and `$x [&g]= 2`.
- `S` over a declared word infix (`1 Sfoo 2`).
- An infix or postfix right after a declaration with no initializer:
  `my $c .. 2`, `my $c.()`, `my $c eq 2`, `my $c R+= 2`, `my @c Z+= 1, 2`,
  `my @c »+=» 1`, `my $c ∪= 2`.
- Pointy signatures the general signature parser reads: `-> Int { }`,
  `-> :$a { }`, `-> \a = 1 { }`, `-> --> Int { }`, `-> $a;; $b { }`,
  `-> Int :a($b) { }`, `-> |c is raw { }`, `-> \a where * > 1 { }`, and
  `if 1 -> $a, { }`.
- `handles` with any term: `handles ['b', 'c']`, `handles { b => 'c' }`,
  `handles ‘b’`, `handles rx/a/`, `handles Any`, `handles «b c»`.
- A role type capture as an attribute type (`has T:D $.x`) and `::?CLASS` /
  `::?ROLE` in type arguments; `my $x will complain { }`.
- `say 1 ... 5 ... 1`, `+“42”`, `+｢42｣`, `"a" ~< 1`, `$a −= 2`,
  `INIT { 1 } andthen 2`, `react { 1 } for 1` and `my $a = react 1`.
