# Arrays in nested assignment lists, `is array[int]`, unknown regex modifiers

- `(($a, @b), $c) = 1, 2, 3` gives the array in the nested list one value. It
  died with "Cannot modify an immutable List".
- `my @a is array[int]` declares a native array, and `my %h is Hash[Int, Str]` a
  typed hash.
- `(my $e := @b[1]) =:= @b[1]` is True.
- An unknown modifier with an argument, a number or a `!` in a regex, such as
  `/:foo(1) x/`, is an `X::Syntax::Regex::UnrecognizedModifier`, and so are
  `:g`, `:ii` and the others that belong in front of the pattern.
- Arithmetic on an instance of a subclass of Range keeps its class (#23813).
