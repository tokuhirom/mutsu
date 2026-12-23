# Bindings and arguments reach variables declared inside their source

`my $x := do { my Int $q = 5; $q }` keeps the declared type, `try`, `LEAVE`, `BEGIN`, `CHECK`, `INIT` and `ENTER` sources bind the variable they end with, `($x := $y) = 9` and `($x := $y)++` parse and write `$y`, and `for (my $q = 7) { $_++ }` loops over the variable itself. An argument list such as `f(my $p = 1, my $q = 2)` now passes two arguments instead of one list ([#23251](https://github.com/tokuhirom/mutsu/issues/23251)).

`List.new(1, $v)` and `List.new(1, my $ = 2)` hold the container of the variable, as `(1, $v)` does, so a store to the element writes the variable. `Pair.new("a", $p)` with a readonly parameter `$p` now holds the value alone.
