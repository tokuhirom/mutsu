# An adverb behind a term that takes none is refused

`say $x :foo`, `f 3 :foo` and `my $y = $x :foo` are compile-time errors ("You can't adverb $x"),
as in rakudo. mutsu dropped the adverb, gave it to the call around the term, or reported
"Two terms in a row". Write a comma (`f 3, :foo`) to pass a named argument.
