# `my @q = ($c ?? $s !! $r) = 5, 6` parses

A list assigned to a parenthesized `?? !!` or `do` block was a syntax error as
the source of another assignment, and `@a[1] = ($c ?? $s !! $r) = 5, 6` left
`$s` alone. Both assign the list to the chosen variable first.
