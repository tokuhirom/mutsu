# Variables declared inside the statements of a class body

A variable of a class or role body now belongs to the body wherever in a
statement its `my` stands. `class C { my $x = $_ given 5; method m { $x } }` was
refused because `$x` was "not declared", as it was with `for`, with
parentheses (`(my $x = 5)`), in a condition (`if my $x = 5 { }`), and for `@x`,
`\x` and `our $x`. With `while` the
method read an undefined value.

The declaration under a `for`, `given`, `while` or `until` modifier happens once,
in the scope the statement stands in, and only the assignment is repeated. So
`my Int $x = $_ for ()` leaves `$x` an `Int`, not `Nil`, and
`my \x = $_ given 5` declares `x`.

`constant z` and `constant $z` are two constants. A `constant $z = 4` near
`constant z = 5` made the bare `z` read 4.

A block that hides a variable bound with `:=` leaves what it is bound to alone:
after `my $v := $x; { my $v = 2 }` an `EVAL` or a class body read `$x` as `Nil`.

`$_` in a class body is the topic around the class. It was the value of the
statement before: `given 9 { class A { my $x = 3; say $_ } }` printed 3.

The names of a signature are the body's own as well: `class C { my (\a, \b) :=
(3, 4); method m { a + b } }` was refused, because `a` was "undeclared".
