# A package variable rebound twice, and defaults of declarations in a list

- A closure of a class body follows a variable that a method rebinds with `:=`
  any number of times. It kept the container of the first rebind.
- `$x := $y` in a routine of a module that declares `our $x` (or of a package
  inside it) binds the module's variable, from a nested block too.
- `(my $x is default(3) = 1, 2)` holds the variable's container and its value,
  not the default: `my $l := (my $ is default(3) = 1, 2); $l[0] = 9` works.
  `(my $x is default(3) = 1); say $x` prints 1.
