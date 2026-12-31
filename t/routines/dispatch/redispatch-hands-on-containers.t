use Test;

# `callsame`, `.+f` and `».f` give the next method the caller's variables
# themselves, not their values (#25897).

plan 45;

class F {
    method f(\h) { h = 8 }
    method rw($h is rw) { $h++ }
    method named(:$k! is raw) { $k++ }
    method two(\a, \b) { a = b; b = 9 }
    method plain($h) { "<$h>" }
    method capture(|c) { c[0]++ }
    method lol(**@a) { @a[0]++; @a[0] }
    method step(\h) { h++ }
}
class G is F {
    method f(|c) { callsame }
    method rw(|c) { nextsame }
    method named(|c) { callsame }
    method two(|c) { callsame }
    method plain(|c) { callsame }
    method capture(|c) { callsame }
    method lol(|c) { callsame }
    method step(\h) { h++; callsame }
}
class H is G {
    method f($h) { callsame }
}

for G, G.new, H, H.new -> $o {
    my $what = $o.^name ~ ($o.defined ?? '.new' !! '');
    my $n = 1;
    $o.f($n);
    is $n, 8, "$what: a variable";
    my @a = 1, 2;
    $o.f(@a[1]);
    is-deeply @a, [1, 8], "$what: an element";
    my @b = 1, 2;
    for @b { $o.f($_) }
    is-deeply @b, [8, 8], "$what: the topic of a loop";
    my @c = 1, 2, 3;
    given @c[1] { $o.f($_) }
    given @c[2] { $o.f($_) }
    is-deeply @c, [1, 8, 8], "$what: the topic of a given";
    my $*d = 1;
    $o.f($*d);
    is $*d, 8, "$what: a dynamic variable";
    my $m = 'f';
    my $x = 1;
    $o."$m"($x);
    is $x, 8, "$what: a method by a computed name";
}

{
    my $n = 1;
    G.rw($n);
    is $n, 2, 'an is rw parameter behind a Capture';
    G.named(k => $n);
    is $n, 3, 'a named argument';
    my ($x, $y) = 1, 2;
    G.two($x, $y);
    is "$x $y", '2 9', 'two variables';
    is G.plain($n), '<3>', 'a parameter that takes the value';
    G.capture($n);
    is $n, 4, 'an element of a Capture';
    is G.lol($n), 5, 'a **@a gets the value';
    is $n, 4, '... in a container of its own';
    G.step($n);
    is $n, 6, 'each method of the chain steps the variable';
    dies-ok { G.f(1) }, 'a value is still no container';
    my Int $i = 1;
    dies-ok { (class :: is F { method f(\h) { h = 'x'; callsame } }).f($i) },
        'the variable keeps its type';
}

class O {
    has $!x = 1;
    has $.y is rw = 1;
    method t { G.f($!x); $!x }
    method u { (F, F)».step($!x); $!x }
}
is O.new.t, 8, 'an attribute';
is O.new.u, 3, 'an attribute in a hyper call';

{
    my $n = 1;
    sub r($n, &c) { c() }
    r('x', { G.f($n) });
    is $n, 8, 'a variable of the closure, with a caller\'s of the same name';
    $n = 1;
    r('x', { (F, F)».step($n) });
    is $n, 3, '... and in a hyper call';
}

{
    my $n = 1;
    G.+step($n);
    is $n, 4, '.+ steps the variable in each class';
    (F, F)».step($n);
    is $n, 6, 'a hyper call';
    my @a = 1, 2;
    (F, F)».step(@a[0]);
    is-deeply @a, [3, 2], '... with an element';
    my $o = O.new;
    (F, F)».step($o.y);
    is $o.y, 3, '... with an attribute behind an accessor';
    my $m = 'step';
    (F, F)»."$m"($n);
    is $n, 8, '... by a computed name';
    my &g = -> $, \h { h++ };
    (F, F)».&g($n);
    is $n, 10, '... of a code object';
    is-deeply <abc bcd>».contains('a'), (True, False), 'a method of a core type';
}
