# `.item` and `item(...)` answer the container

`my $y := $x.item`, `item($x)++` and `item(%h<a>) = 3` reach the variable or the
element. The bind took a copy, and the other two died (#23831).
