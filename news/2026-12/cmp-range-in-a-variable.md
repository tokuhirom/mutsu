# `cmp` compares a Range in a `$` variable as a Range

With `my $r = 1..3`, `$r cmp (1, 2, 4)`, `$r before …` and `$r after …`
compared the Range's string. They now compare its elements, as they did for a
Range written in place.
