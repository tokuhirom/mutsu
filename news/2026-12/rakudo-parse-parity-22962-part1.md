# A parser hang and 37 more constructs rakudo parses (#22962, part 1)

kfly8 reported that `mutsu_syntax::parse` never returned on
`say (react for 1 { })`, and listed constructs Rakudo 2026.11 parses that
`mutsu-syntax` rejected (#22962). The hang and rows 1-37 are fixed:

- A parenthesised statement whose modifier the modifier parser declines
  (`(1 for 1 { })`) looped forever; it is now the "Two terms in a row" error,
  and `(react for 1 { })` / `[react for 1 { }]` parse as the `react` prefix over
  the loop.
- `my class C { } for 1;`, `my enum E <a b> if 1;` and `my subset S of Int if 1;`:
  a declaration takes a modifier on its line.
- `my $x = do { 1 } for 1;`: only a `do` that opens its statement is the
  obsolete `do ... for` idiom.
- `(L: do for ^3 { $_ })`, `repeat -> $x { } until 1`, `repeat -> { } while 0`
  and `given 1 -> { }`.
- `token tok:sym("a" ~ "b")`, `token tok:sym["ab"]` and
  `proto token tok:sym("ab")` name the rule from the value.
- `@a .= [1]`, `%h .= {1}`, `%h .= <a>`, `$s .= (1)`: a postcircumfix after `.=`.
- `@a[] = 1` and `%h{} = 1`.
- `(&f o= &f)` and `&f ∘= &f`.
- An adverb after `%%`, `cmp`, `max` and the other non-chaining word operators,
  and after an `R` metaoperator (`2 R+ 3 :flag`, `2 Rpw 3 :mod(1)`).
- The negate metaoperator over a declared infix (`1 !same-as 2`).
- The loop, routine and supply phasers as terms (`say (FIRST { 1 })`,
  `say (FIRST my $x = 5)`, `(NEXT { })`, `(PRE { })`, `(CLOSE { })`, ...).
