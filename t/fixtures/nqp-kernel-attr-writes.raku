# Shapes for t/vm/nqp-kernel-attr-writes.t (ADR-9291 K2): `nqp::bindattr_i` /
# `nqp::bindattr_n` on an object the loop holds, buffered per iteration and
# committed at its end. Each sub reads the outer `$w` so that it runs on the
# VM (where loop kernels run), not as a TRIR routine.
use nqp;

my $w = 'outer';

class Counter { has int $.n; has int $.m; has num $.f }

# A counter bumped through its own read: read before write, each iteration.
sub bump(int $n) {
    my int $i = 0;
    # `.new` keeps the sub off TRIR (which takes an `nqp::create` sub).
    my $c := Counter.new(n => 0);
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        nqp::bindattr_i($c, Counter, '$!n', nqp::add_i(nqp::getattr_i($c, Counter, '$!n'), 2)),
        ($i = nqp::add_i($i, 1))));
    "$w {nqp::getattr_i($c, Counter, '$!n')}"
}
say bump(1000);

# Two attributes, one written from the loop variable, one `num`.
sub two(int $n) {
    my int $i = 0;
    my $c := Counter.new(n => 0, m => 0, f => 0e0);
    while $i < $n {
        nqp::bindattr_i($c, Counter, '$!m', $i);
        nqp::bindattr_n($c, Counter, '$!f', nqp::getattr_n($c, Counter, '$!f') + 0.5e0);
        $i = $i + 1;
    }
    "$w {$c.m} {$c.f}"
}
say two(1000);

# A write under a condition.
sub cond(int $n) {
    my int $i = 0;
    my $c := Counter.new(n => 0);
    while $i < $n {
        if $i % 3 == 0 { nqp::bindattr_i($c, Counter, '$!n', nqp::getattr_i($c, Counter, '$!n') + 1) }
        $i = $i + 1;
    }
    "$w {$c.n}"
}
say cond(1000);

# A bail after the write in the same iteration (the `+` overflows): the rerun
# must not apply the write twice.
sub bail-after(int $n) {
    my int $i = 0; my $s = 9223372036854775000;
    my $c := Counter.new(n => 0);
    while $i < $n {
        nqp::bindattr_i($c, Counter, '$!n', nqp::getattr_i($c, Counter, '$!n') + 1);
        $s = $s + 1;
        $i = $i + 1;
    }
    "$w {$c.n} $s"
}
say bail-after(1000);

# A read after the write in the same iteration: the region must not take it.
sub read-after(int $n) {
    my int $i = 0; my int $t = 0;
    my $c := Counter.new(n => 0);
    while $i < $n {
        nqp::bindattr_i($c, Counter, '$!n', $i);
        $t = $t + nqp::getattr_i($c, Counter, '$!n');
        $i = $i + 1;
    }
    "$w $t"
}
say read-after(1000);

# The written object under a second name, read after the write: the region
# must not take it (the read would miss the buffered value).
sub alias(int $n) {
    my int $i = 0; my int $t = 0;
    my $c := Counter.new(n => 0);
    my $d := $c;
    while $i < $n {
        nqp::bindattr_i($c, Counter, '$!n', $i);
        $t = $t + nqp::getattr_i($d, Counter, '$!n');
        $i = $i + 1;
    }
    "$w $t"
}
say alias(1000);

# Writes interleaved with inlined accessor reads: `.n` read before its own
# write, `.m` read after the `$!n` write (a different attribute). The object
# sits in a `Scalar`, so rakudo needs `nqp::decont` for the bind.
sub accessor(int $n) {
    my int $i = 0; my int $t = 0;
    my $c = Counter.new(n => 0, m => 5);
    while $i < $n {
        nqp::bindattr_i(nqp::decont($c), Counter, '$!n', $c.n + 3);
        $t = $t + $c.m;
        $i = $i + 1;
    }
    "$w {$c.n} $t"
}
say accessor(1000);

# `nqp::bindattr` of an `Int` / `Num` into an attribute that holds that kind
# (the attribute's kind is the one at entry). `nqp::add_i($i, 0)` binds a
# value: rakudo binds a native lexical itself.
class Box { has $.a; has $.b }
sub obj-int(int $n) {
    my int $i = 0;
    my $c := Box.new(a => 0, b => 1e0);
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        nqp::bindattr($c, Box, '$!a', nqp::add_i($i, 0)),
        nqp::bindattr($c, Box, '$!b', nqp::getattr($c, Box, '$!b') + 0.5e0),
        ($i = nqp::add_i($i, 1))));
    "$w {$c.a} {$c.b}"
}
say obj-int(1000);

# An attribute that starts as a type object: the first iterations run on the
# generic path, the kernel takes the rest.
sub obj-from-any(int $n) {
    my int $i = 0;
    my $c := Box.new;
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        nqp::bindattr($c, Box, '$!a', nqp::add_i($i, 1)),
        ($i = nqp::add_i($i, 1))));
    "$w {$c.a}"
}
say obj-from-any(1000);

# A value of another kind keeps the generic path.
sub obj-str(int $n) {
    my int $i = 0;
    my $c := Box.new(a => 0);
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        nqp::bindattr($c, Box, '$!a', 'x'),
        ($i = nqp::add_i($i, 1))));
    "$w {$c.a}"
}
say obj-str(1000);

# Writes nothing in the loop reads: the kernel stores them once, at the end
# of its run (ADR-9291 §A1.3, deferred commit).
sub defer-plain(int $n) {
    my int $i = 0;
    my $c := Counter.new(n => 7, f => 0e0);
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        nqp::bindattr_i($c, Counter, '$!n', nqp::add_i($i, 0)),
        nqp::bindattr_n($c, Counter, '$!f', $i + 0.5e0),
        ($i = nqp::add_i($i, 1))));
    "$w {$c.n} {$c.f}"
}
say defer-plain(1000);

# A deferred write that stops before the bail (the `+` overflows near
# iteration 808): the bail must store the last completed iteration's value,
# since the interpreter's iterations after it do not write.
sub defer-bail(int $n) {
    my int $i = 0; my $s = 9223372036854775000;
    my $c := Counter.new(n => 7);
    while $i < $n {
        if $i < 500 { nqp::bindattr_i($c, Counter, '$!n', nqp::add_i($i, 0)) }
        $s = $s + 1;
        $i = $i + 1;
    }
    "$w {$c.n} $s"
}
say defer-bail(1000);

