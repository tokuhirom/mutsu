# A routine that is not `is rw` answers a value, and slices keep their elements

A routine that is not `is rw` answered the container it read last when its value
came from a `return`, an `if`, a `do` block, a ternary or parentheses, so a
caller that bound the result saw later writes. It now answers the value, as in
Rakudo:

```raku
class A { has $.x = 1; method m is rw { $!x } }
sub f($h) { return $h.m }
my $a = A.new;
my $r := f($a);
$a.m = 5;
say $r;    # 1, was 5
```

Also fixed:

- `my $r = (@a[0, 1])`, `do { @a[0, 1] }` and `$c ?? @a[0, 1] !! 0` hold the
  elements' containers, as `my $r = @a[0, 1]` does. A method called on them
  (`do { @a[0, 1] }.map({ $_++ })`) and a loop over them write to the array.
- `(COND ?? f() !! B) = 1, 2` assigns to what an `is rw` routine or an accessor in
  the taken branch answers.
- `@a[1.2..2.5] = 8, 9` and `@a[1.2..*] = 8, 9` write to the positions that the
  subscript reads.
- An assignment to the result of an operator (`($x++) = 3`, `(@a>>.Int) = 3, 4`,
  `"$x" = 3`) stopped the program with an internal error about RakuAST before it
  ran. It now fails, or not, when it is reached, as in Rakudo.
