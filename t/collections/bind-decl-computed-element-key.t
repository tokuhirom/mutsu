use Test;

# `my $x := @a[EXPR]` / `my $x := %h{EXPR}` inside a hot loop, with a key
# computed from other variables (#22399): the declaration binds the
# element's own container on every iteration.

plan 9;

sub write-through(int $n) {
    my @a = 0 xx 10;
    my int $i = 0;
    while $i < $n {
        my $e := @a[$i % 10];
        $e = $e + 1;
        $i = $i + 1;
    }
    @a
}
is write-through(200).join(','), (20 xx 10).join(','), 'a computed positional bind writes through to the element';

sub reads(int $n) {
    my @a = ^10;
    my int $i = 0;
    my $sum = 0;
    while $i < $n {
        my $e := @a[($i * 3) % 10];
        $sum = $sum + $e;
        $i = $i + 1;
    }
    $sum
}
is reads(200), 900, 'a computed key of several ops reads the right elements';

sub autoviv(int $n) {
    my @a;
    my int $i = 0;
    while $i < $n {
        my $e := @a[$i + 0];
        $e = $i;
        $i = $i + 1;
    }
    @a
}
is autoviv(50).elems, 50, 'binding a missing element creates it';
is autoviv(50)[49], 49, 'and the bound variable writes into it';

sub hash-key(int $n) {
    my %h = a => 0, b => 0;
    my @k = <a b>;
    my int $i = 0;
    while $i < $n {
        my $e := %h{@k[$i % 2]};
        $e = $e + 1;
        $i = $i + 1;
    }
    %h
}
is-deeply hash-key(100), %(a => 50, b => 50), 'a computed hash key binds the value container';

sub fresh(int $n) {
    my @a = ^10;
    my @seen;
    my int $i = 0;
    while $i < $n {
        my $e := @a[$i % 10];
        @seen.push: $e;
        $i = $i + 1;
    }
    @seen
}
is fresh(30).join(','), ((^10) xx 3).flat.join(','), 'each iteration binds a fresh declaration';

sub for-loop(int $n) {
    my @a = 0 xx 4;
    for ^$n -> $i {
        my $e := @a[$i % 4];
        $e++;
    }
    @a
}
is for-loop(100).join(','), '25,25,25,25', 'a for parameter as the key';

sub list-elem(int $n) {
    my @a = 1, 2, 3;
    my int $i = 0;
    my $last;
    while $i < $n {
        my $e := @a[$i % 3];
        $last = $e.VAR.^name;
        $i = $i + 1;
    }
    $last
}
is list-elem(30), 'Scalar', 'the bound variable is the element container';

sub negative(int $n) {
    my @a = ^10;
    my int $i = 0;
    my $r;
    while $i < $n {
        $r = (try { my $e := @a[$i - 20]; $e }) // 'died';
        $i = $i + 1;
    }
    $r
}
is negative(5), 'died', 'a negative computed index still fails';
