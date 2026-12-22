# More constructs rakudo parses (#22962, part 10)

More of the constructs in #22962 now parse, and run as they do in Rakudo
2026.11:

- `/ :dba('name') a /`: the internal `:dba` modifier names a group and
  does not change what matches;
- `class N:: { }`: a package name may end with `::`;
- `my ($a is default(1))`: `is default` on a variable of a signature
  declaration, and `my ($a, $b) .= new`, which dies with rakudo's message;
- `1 ⁇ 2 ‼ 3` is the ternary, `1½` adds the vulgar fraction to the number,
  and `1 . abs` is a method call;
- `[+]<1 2>` subscripts the reduction, `qx(...)` calls a routine named `qx`
  (`qx{...}` is still the quote), and `require(EXPR)` takes the
  parenthesized expression;
- `sub f { } + 1` and `sub f { }.name`: an infix or a method call after a
  sub declaration applies to the `Sub`;
- `=end pod` inside a nested `=begin code` is text of the code block.
