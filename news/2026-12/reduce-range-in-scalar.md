# A Range in a scalar is one value to a reduction

`my $r = 1..3; [+] $r` adds one value, the range's number of elements (3), and
`[~] $r` gives its string, as in Rakudo. mutsu went through the elements.
`[+] 1..3` is still 6.
