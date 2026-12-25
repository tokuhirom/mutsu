use Test;

# Binding another name of a variable again (`$p := 5`) leaves the variable
# alone, also when a closure captures the variable and another block binds it
# (`$x := 5`), which gives it a binding cell of its own.

plan 10;

is do { my $x = 1; sub h($p is rw) { $p := 5 }; h($x); $x }, 1, 'an `is rw` parameter';
is do { my $x = 1; given $x -> $v is rw { $v := 5 }; $x }, 1, 'the parameter of `given`';
is do { my $x = 1; given $x { $_ := 5 }; $x }, 1, 'the topic of `given`';
is do { my $x = 1; for $x -> $v is rw { $v := 5 }; $x }, 1, 'the parameter of `for`';

is do { my $x = 1; for $x { $_ := 5 }; $x }, 1, 'the topic of `for`';
is do { my $x = 1; for $x { $_ = 7; $_ := 5 }; $x }, 7, 'the topic of `for`, after an assignment';
is do { my $x = 1; my $y = 2; for $x, $y { $_ := 5 }; "$x $y" }, '1 2', 'the topic of `for` over a list';
is do { my ($x, $y) = 1, 2; for $x, $y -> $v is rw, $w is rw { $v := 5; $w = 6 }; "$x $y" }, '1 6',
    'the parameters of `for` over a list';
is do { my ($x, $y) = 1, 2; my $r = { $x }; for $x, $y { $_++ }; $x := 9; $r() ~ $y }, '93',
    'the closure follows the variable after a `for` over it';

is do { my $x = 1; $x := 5; my $read = { $x }; $read() }, 5, 'the variable itself';
sub capture { my $x = 1; my $read = { $x++ }; $x := 3; $read(); $x }
