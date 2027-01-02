our $n is export = 7;
our @l is export = 1, 2;
our %m is export = k => 1;
sub scaled($by) is export { $n * $by }
sub listed($sep) is export { @l.join($sep) }
sub held($key) is export { %m{$key} }
sub step-by($by) is export { $n += $by; $n }
sub shown-with($x) is export { "$n $x" }
sub alone($x) is export { $n }
