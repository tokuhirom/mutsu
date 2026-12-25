# Pod directives end with their header

`=config`, `=alias`, `=counter` and `=place` hold no text, but mutsu skipped the
lines after them up to a blank one: in

    =config head1 :numbered
    say 1;

the `say` never ran. They now end with their header (`=   :key` lines
included). Text in a header that is no part of it (`=begin foo x`,
`=for item # x`) is refused as in rakudo, "An error in RakuDoc syntax is
suspected", instead of being dropped.

Two related differences are gone too. A `#=` inside the body of an `enum` or a
`subset` no longer documents that type, which is declared only at its end, and
a `#|` there does. And `&?ROUTINE` outside a routine is an undeclared routine
at compile time in a program, as it already was in an `EVAL`, where it was
`Nil`.
