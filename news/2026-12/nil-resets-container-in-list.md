# `Nil` assigned to an element of a List resets the variable in it

`my $l = ($s, 2); $l[0] = Nil` stored a `Nil` in `$s`; `$s` is now `Any`.
`@d.map({ $_ = Nil })` resets each element to the `is default` value of `@d`.
