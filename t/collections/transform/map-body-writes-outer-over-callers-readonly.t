use Test;

# A block run by `.map`, `.grep`, `.first` or `gather` writes the variable of
# the routine it is written in, also while a caller holds a read-only variable
# of the same name.

plan 9;

sub mapped(@s) {
    my $n = 0;
    (^3).map({ if @s[$_] { $n = 1; 1 } else { $n } }).List
}
sub pointy(@s) {
    my $n = 0;
    (^@s).map(-> $i {
        if $n == 0 { if @s[$i] { $n = 1; 1 } else { Nil } }
        else { my $m = ++$n; if $i == 2 { $n = 0; $m } else { $m } }
    }).List
}
sub operators(@s) {
    my $n = 0;
    (^3).map({ if @s { ++$n; $n += 2; $n ~= 'x'; $n = 3; 1 } }).eager;
    $n
}
sub nested(@s) {
    my $n = 0;
    (^2).map({ if @s { my &g = { $n = 4; 1 }; g() } }).eager;
    $n
}
sub grepped(@s) { my $n = 0; @s.grep({ if @s { $n = 1; 1 } }).List }
sub found(@s)   { my $n = 0; @s.first({ if @s { $n = 1; 1 } }) }
sub gathered(@s) { my $n = 0; (gather { for @s { $n = $_; take $n } }).List }

for 5 -> $n {
    is-deeply mapped((0, 1, 1)), (0, 1, 1), 'a .map block with an if';
    is-deeply pointy((0, 1, 1, 1, 0)), (Nil, 1, 2, 1, 2), 'a pointy .map block';
    is operators((1,)), 3, 'every kind of write';
    is nested((1,)), 4, 'a closure in the .map block';
    is-deeply grepped((0, 1)), (0, 1), 'a .grep block';
    is found((7, 1)), 7, 'a .first block';
    is-deeply gathered((3, 4)), (3, 4), 'a gather block';
    is $n, 5, 'the variable of the caller is untouched';
}
sub own($x) { my $n = $x; (^2).map({ $n = $n + 1; $n }).List }
is-deeply own(5), (6, 7), 'without such a caller';
