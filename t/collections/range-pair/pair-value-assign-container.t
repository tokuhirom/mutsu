use Test;

# An assignment evaluates to the assigned Scalar container, so a Pair built
# from one (`key => ($var = v)`, `key => ($ = v)`) holds that container.
# The anonymous `$` is one state cell per expression site. From ArrayHash's
# `take $k => $=$v`; expected values are rakudo 2026.11's (#21046).

plan 10;

{
    my $pair = key => ($ = 1);
    is $pair.value.VAR.^name, 'Scalar', 'anonymous assignment keeps its Scalar';
    my $alias := $pair.value;
    $alias = 4;
    is $pair.value, 4, 'a write through the bound value reaches the Pair';
}

{
    sub f($n) { k => ($ = $n) }
    my $a = f(1);
    my $b = f(2);
    is $a.value, 2, 'one anonymous state cell per expression site';
    ok $a.value =:= $b.value, 'both calls hand back the same container';
    my $raw := $a.value;
    $raw = 3;
    is $b.value, 3, 'a write shows through every Pair holding it';
}

{
    my $y;
    my $p = key => ($y = 1);
    is $p.value.VAR.^name, 'Scalar', 'named-variable assignment keeps its Scalar';
    my $q := $p.value;
    $q = 4;
    is $y, 4, 'the Pair value aliases the assigned variable';
}

{
    $_ = 0;
    my $r = k => ($_ = 3);
    $r.value = 6;
    is $_, 6, 'assignment to the topic aliases the topic';
}

{
    my %h = a => ($ = 1), b => ($ = 2);
    is-deeply %h, {a => 1, b => 2}, 'hash built from anonymous-assignment pairs';
    my $z = 1;
    is (k => ($z += 2)).value, 3, 'an op-assignment still yields its value';
}
