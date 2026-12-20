use Test;

# Closures of one `.map` body created by different calls share the loop plan
# when their captures have the same shape (ADR-22833 Amendment 1). A plan
# must never be reused where the shape differs: a captured cell against a
# plain value, a captured name that shadows a caller's, or the same body in
# another scope.
plan 10;

class P {
    has $.k = 3;
    method ev(@a) { @a.kv.map(-> $i, $p { $i + $p * $!k }).sum }
}
my $o = P.new;
my @r = (^4).map({ $o.ev([1, 2]) });
is-deeply @r, [10, 10, 10, 10], 'repeated method calls agree';
is P.new(k => 10).ev([1, 2]), 31, 'another invocant is read, not the first one';

sub scale(@a, $f) { @a.map({ $_ * $f }).List }
is-deeply scale([1, 2], 2), (2, 4), 'a captured parameter';
is-deeply scale([1, 2], 5), (5, 10), '... read afresh on the next call';

sub cell(@a) {
    my $n = 0;
    my @out = @a.map({ $n++; $_ + $n });
    (@out, $n)
}
is-deeply cell([10, 20]), ([11, 22], 2), 'a captured variable the body writes';
is-deeply cell([1]), ([2], 1), '... starts over in the next call';

sub shadow(@a) {
    my $_x = 7;
    @a.map({ $_ + $_x }).List
}
my $_x = 100;
is-deeply shadow([1]), (8,), 'a captured name wins over a same-named outer variable';
is-deeply [1].map({ $_ + $_x }).List, (101,), 'the same shape at program scope reads its own';

sub maker($c) { -> @a { @a.map({ $_ ~ $c }).List } }
my &f = maker('a');
my &g = maker('b');
is-deeply f(<x y>), <xa ya>, 'closures from one maker';
is-deeply g(<x y>), <xb yb>, '... each read its own capture';
