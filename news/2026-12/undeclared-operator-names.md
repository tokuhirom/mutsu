# `&infix:<foo>`, `@a»+»1` and `my ($a $b)` are compile-time errors

Three forms that Rakudo refuses were accepted:

- the name of an operator that nothing declares, used as a value
  (`&infix:<foo>`, `&postfix:<foo>`, `&circumfix:<a b>`);
- a hyper operator that touches its operand (`@a»+»1`), and a hyper method call
  without its dot (`@a»abs`). Write `@a »+» 1` and `@a».abs`;
- a declaration list without commas (`my ($a $b)`).

`circumfix:<{ }>`, `circumfix:<:{ }>`, `prefix:<|>` and `postfix:<ⁿ>` can now be
called by name and passed as values, and `&circumfix:<[ ]>` is the routine
instead of `Nil`.
