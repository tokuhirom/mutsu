use Test;

# A `:=` bind of a scalar the loop also reads and writes (#22399): the bound
# name sees every later change of its source, inside the loop and after it.

plan 16;

sub decl-read(int $n) {
    my int $i = 0;
    my $x;
    while $i < $n { my $y := $i; $x = $y; $i = $i + 1 }
    $x
}
is decl-read(1000), 999, 'my $y := $i; $x = $y reads the current $i';

sub decl-sum(int $n) {
    my $i = 0;
    my $s = 0;
    while $i < $n { my $y := $i; $s = $s + $y * 2; $i = $i + 1 }
    $s
}
is decl-sum(1000), 999000, 'an untyped source, read in an expression';

sub rebind(int $n) {
    my $i = 0;
    my $x;
    while $i < $n { $x := $i; $i = $i + 1 }
    ($x, $x =:= $i)
}
is-deeply rebind(500), (500, True), '$x := $i in the loop: $x is $i afterwards';

sub after-write(int $n) {
    my $i = 0;
    my $x;
    while $i < $n { $x := $i; $i = $i + 1 }
    $x = 42;
    $i
}
is after-write(1000), 42, 'a store through the alias after the loop reaches the source';

sub num-source(int $n) {
    my $f = 0.5e0;
    my $acc = 0e0;
    my int $k = 0;
    while $k < $n { my $g := $f; $acc = $acc + $g; $f = $f + 1e0; $k = $k + 1 }
    $acc
}
is num-source(100), 5000e0, 'a Num source';

sub read-before(int $n) {
    my int $i = 0;
    my $x = 100;
    my $s = 0;
    while $i < $n { $s = $s + $x; $x := $i; $i = $i + 1 }
    $s
}
is read-before(1000), 100 + (1..999).sum, 'a read before the rebind sees the previous binding';

sub cond-bind(int $n) {
    my int $i = 0;
    my $x = -1;
    my $s = 0;
    while $i < $n {
        if $i > 4 { $x := $i }
        $s = $s + $x;
        $i = $i + 1;
    }
    $s
}
is cond-bind(1000), -5 + (5..999).sum, 'a bind under a condition';

sub write-alias(int $n) {
    my $i = 0;
    my $c = 0;
    while $i < $n { my $y := $i; $y = $y + 2; $c = $c + 1 }
    ($i, $c)
}
is-deeply write-alias(2000), (2000, 1000), 'a store through the bound name moves the source';

sub big(int $n) {
    my $i = 9223372036854775800;
    my $x;
    my int $k = 0;
    while $k < $n { my $y := $i; $x = $y; $i = $i + 1; $k = $k + 1 }
    $x
}
is big(1000), 9223372036854776799, 'the source grows past 64 bits';

sub two(int $n) {
    my int $i = 0;
    my $j = 10;
    my $s = 0;
    while $i < $n { my $a := $i; my $b := $j; $s = $s + $a * $b; $i = $i + 1; $j = $j + 1 }
    $s
}
is two(1000), (^1000).map({ $_ * (10 + $_) }).sum, 'two aliases in one body';

sub closure-after(int $n) {
    my int $i = 0;
    my $x;
    while $i < $n { $x := $i; $i = $i + 1 }
    my &f = { $x };
    $i = 77;
    f()
}
is closure-after(1000), 77, 'a closure over the alias after the loop sees the source';

sub for-loop(int $n) {
    my $t = 0;
    my $s = 0;
    for ^$n -> $k { my $u := $t; $s = $s + $u; $t = $t + $k }
    $s
}
is for-loop(1000), (^1000).map({ $_ * ($_ - 1) div 2 }).sum, 'inside a for loop';

sub sigilless-read(int $n) {
    my int $i = 0;
    my $x;
    while $i < $n { my \y = $i; $x = y; $i = $i + 1 }
    $x
}
is sigilless-read(1000), 999, 'my \y = $i reads the current $i';

sub sigilless-late(int $n) {
    my $i = 0;
    my $s = 0;
    while $i < $n { my \y = $i; $i = $i + 1; $s = $s + y }
    $s
}
is sigilless-late(1000), (1..1000).sum, 'a sigilless name bound to a variable follows its later change';

sub sigilless-write(int $n) {
    my $i = 0;
    my $c = 0;
    while $i < $n { my \y = $i; y = y + 2; $c = $c + 1 }
    ($i, $c)
}
is-deeply sigilless-write(2000), (2000, 1000), 'a store through a sigilless name moves its variable';

sub sigilless-value(int $n) {
    my $i = 0;
    my $r = 0;
    while $i < $n {
        my \y = $i + 1;
        $r++ unless try { y = 0; True };
        $i = $i + 1;
    }
    $r
}
is sigilless-value(1000), 1000, 'a sigilless name of a value stays readonly';
