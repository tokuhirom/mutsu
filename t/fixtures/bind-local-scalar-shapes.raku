# `$t := $u` between scalar locals (ADR-9291 D3). Run by
# t/vm/bind-local-scalar.t with the slot bind on and with
# MUTSU_BIND_LOCAL_SLOT=off: every line must come out the same.

use nqp;

my $w = 'outer';   # an outer read keeps the subs off TRIR, like module code

# Rebinding in a loop: a write through either name reaches the other.
sub rebind-loop(int $n) {
    my int $i = 0;
    my $t;
    my $u = 0;
    while $i < $n {
        $t := $u;
        $t = $t + 1;
        $i = $i + 1;
    }
    $u = $u * 10;
    "$w $t $u"
}
say rebind-loop(1000);

# Alternating between two sources.
sub alternate(int $n) {
    my int $i = 0;
    my $a = 0;
    my $b = 0;
    my $t;
    while $i < $n {
        if $i % 2 { $t := $a } else { $t := $b }
        $t = $t + $i;
        $i = $i + 1;
    }
    "$w $a $b $t"
}
say alternate(1000);

# A closure over the target sees every rebind.
sub captured(int $n) {
    my int $i = 0;
    my $t;
    my $u = 'u';
    my $v = 'v';
    my &peek = { $t };
    my @seen;
    while $i < $n {
        $t := $i % 2 ?? $u !! $v;
        $t := $u if $i == $n - 1;
        $i = $i + 1;
    }
    @seen.push(peek());
    $u = 'changed';
    @seen.push(peek());
    "$w @seen[]"
}
say captured(400);

# A typed source keeps its type through the alias.
sub typed-source() {
    my Int $u = 1;
    my $t;
    $t := $u for ^300;
    $t = 5;
    my $err = (try { $t = 'str'; 'no error' }) // $!.^name;
    "$w $u $err"
}
say typed-source();

# The alias is a Scalar container, the same one as the source's.
sub container-identity() {
    my $u = 3;
    my $t;
    $t := $u for ^300;
    "$w {$t.VAR.^name} {$t.VAR === $u.VAR}"
}
say container-identity();

# A Pair source.
sub pair-source() {
    my $u = (a => 1);
    my $t;
    $t := $u for ^300;
    "$w {$t.key} {$t.value}"
}
say pair-source();

# A source that is itself bound to a third variable.
sub chained() {
    my $x = 1;
    my $u := $x;
    my $t;
    $t := $u for ^300;
    $t = 42;
    "$w $x $u $t"
}
say chained();

# The `nqp::` form: a sunk `($t := $u)` in an `nqp::while` body.
sub nqp-rebind(int $n) {
    my int $i = 0;
    my $t;
    my $u = 0;
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        ($t := $u),
        ($t = $t + 2),
        ($i = nqp::add_i($i, 1))));
    "$w $t $u"
}
say nqp-rebind(500);

# A value bind leaves the target readonly; a container rebind after it
# makes it writable again (the readonly registry follows the binding).
sub value-then-container() {
    my $t;
    my $u = 1;
    for ^300 {
        $t := 5;
        $t := $u;
        $t = $t + 1;
    }
    "$w $u"
}
say value-then-container();
