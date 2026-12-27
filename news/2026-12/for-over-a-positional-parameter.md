# `for $w` over a parameter typed with a subset of `Positional`

`subset F of Positional; sub f(F $w) { for $w { … } }` ran once, with the whole
list. It now runs over the elements, as it did for `Positional $w`. A variable declared in `$( … )` also belongs to the scope around
it: `my $b = $(my $a = 5; $a); say $a`.
