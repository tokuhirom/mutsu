# A Range in a scalar is one value to a numeric reduction

`my $r = 1..3; [+] $r` adds one value, the range's number of elements (3), as in
Rakudo. mutsu went through the elements. `[+] 1..3` is still 6, and `[~] $r`
still joins the elements.
