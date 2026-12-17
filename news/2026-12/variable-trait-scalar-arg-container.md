# A variable trait's `$` argument arrives as its container

`my @a is circular(my $)` passed the handler the variable's value, not its
Scalar, so a `:$circular! is raw` parameter saw `.VAR.^name eq 'Any'` and
Array::Circular could not reject a non-constant size. A bare `$` variable or a
`$` declaration given as a custom variable trait's argument now reaches the
handler as its container, as in Rakudo, and an assignment through it lands in
the variable (#22442).
