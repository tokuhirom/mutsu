# Multi dispatch reads an aliased named array's type as an element type

In `Str :f(:@foo)` the `Str` constrains the elements of `@foo`, and the sigil sits on the alias, not on the external name `f`. Binding a plain sub got this right, but the multi-dispatch check read the sigil-less outer name and tested `Str` against the whole array. No candidate matched, and the call died with "Cannot resolve caller". The check now reads the name that carries the sigil, through any number of alias levels (`:fooo(:f(:@foo))`).

Getopt::Long's `t/basic.rakutest` declares `multi main(*@, Str :fooo(:f(:@foo)), Bool :$bar)` and calls it with the parsed options (#21260).
