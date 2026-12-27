# A placeholder declared again, and `$()` in 6.c

`{ @^a; my @a; @a }` and `{ $:a; my $a; $a }` answered an empty variable: a `my`
that names a placeholder parameter without its twigil is the parameter itself,
as it already was for `$^a`.

In `use v6.c`, a contextualizer that holds nothing reads the match: `$()` is what
the match made, or its text, and `@()` and `%()` are its positional and its named
captures. Later language versions keep the empty list.
