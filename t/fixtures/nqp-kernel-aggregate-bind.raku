# Shapes of `$t := @a` / `$t := %h` inside loops a kernel may take
# (ADR-9291 D7): t/vm/nqp-kernel-aggregate-bind.t runs this file with loop
# kernels on and off and compares both with rakudo's answers.
use nqp;

my $tag = 'outer';

# The nqp-shaped rebind: the bind runs once per kernel run.
sub rebind(int $n) {
    my int $i = 0;
    my $last;
    my @values = 1, 2, 3;
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        ($last := @values),
        ($i = nqp::add_i($i, 1))));
    @values.push(4);
    "$tag {$last.elems} {$last[3]}"
}
my $r;
$r = rebind(1000) for ^20;
say $r;

# A hash source, in a Raku `while`.
sub hash-bind(int $n) {
    my int $i = 0;
    my $t;
    my %h = a => 1;
    while $i < $n { $t := %h; $i = $i + 1 }
    %h<b> = 2;
    "$tag {$t.keys.sort.join(',')}"
}
$r = hash-bind(1000) for ^20;
say $r;

# A loop that runs no iteration binds nothing.
sub no-iteration(int $n) {
    my int $i = 0;
    my $t;
    my @a = 1;
    while $i < $n { $t := @a; $i = $i + 1 }
    "$tag {$t.defined}"
}
$r = no-iteration(1000) for ^20;
say $r;
say no-iteration(0);

# Two binds of one target alternate: never settled.
sub alternate(int $n) {
    my int $i = 0;
    my $t;
    my @a = 1;
    my @b = 2, 2;
    while $i < $n {
        if $i % 2 { $t := @a } else { $t := @b }
        $i = $i + 1
    }
    "$tag {$t.elems}"
}
$r = alternate(1001) for ^20;
say $r;

# An Int overflow after the bind bails its iteration, which reruns the bind
# on the generic path.
sub overflow(int $n) {
    my int $i = 0;
    my $t;
    my @a = 7;
    my $big = 9223372036854775000;
    while $i < $n { $t := @a; $big = $big + 1; $i = $i + 1 }
    "$tag {$t[0]} $big"
}
$r = overflow(1000) for ^20;
say $r;

# Binds of two targets to one source.
sub two-targets(int $n) {
    my int $i = 0;
    my $t;
    my $u;
    my @a = 1, 2;
    while $i < $n { $t := @a; $u := @a; $i = $i + 1 }
    @a.push(3);
    "$tag {$t.elems} {$u.elems}"
}
$r = two-targets(1000) for ^20;
say $r;
