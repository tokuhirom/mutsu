# `.x` as the last value of a block, or in the list a block answers: the
# container of an `is rw` attribute, the value of any other.
use Test;

class P { has $.n; has $.m; has $.w is rw; has @.list; has %.h; has Int @.ints; }
my @o = (3, 1, 2).map({ P.new(n => $_, m => "m$_", w => $_ * 10, list => (1 .. $_), h => %(a => $_), ints => [$_, 0]) });

for ^3 {
    is-deeply @o.map({ .n }).List, (3, 1, 2), 'a block that ends in an accessor';
    is-deeply @o.map({ (.n, .m) }).List, ((3, 'm3'), (1, 'm1'), (2, 'm2')), 'two in a list';
    is-deeply @o.map({ .m => .n }).List, ((m3 => 3), (m1 => 1), (m2 => 2)), 'as a pair';
    is-deeply @o.map({ .list }).map(*.elems).List, (3, 1, 2), 'an array attribute';
    is-deeply @o.map({ .h<a> }).List, (3, 1, 2), 'a hash attribute';
    is-deeply @o.map({ .ints }).map(*.of).List, (Int, Int, Int), 'a typed array keeps its type';
    is-deeply @o.map({ (.w, .n) }).List, ((30, 3), (10, 1), (20, 2)), 'an rw attribute beside a plain one';
    is-deeply @o.sort({ .n }).map(*.m).List, <m1 m2 m3>, 'sort by a method';
    is-deeply @o.sort(*.w).map(*.m).List, <m1 m2 m3>, 'sort by an rw attribute';
    is-deeply @o.sort({ -.n, .m }).map(*.m).List, <m3 m2 m1>, 'sort by two keys';
    is-deeply @o.sort({ $^a.n <=> $^b.n }).map(*.m).List, <m1 m2 m3>, 'sort by a comparison';
    is @o.max(*.n).m, 'm3', 'max by a method';
    is @o.min({ .n }).m, 'm1', 'min by a block';
    is @o.min(-> $p { $p.m }).m, 'm1', 'min by a pointy block';
}

# Writes through the containers.
{
    $_ = 7 for @o.map({ .w });
    is-deeply @o.map(*.w).List, (7, 7, 7), 'the containers of an rw attribute';
    throws-like { $_ = 7 for @o.map({ .n }) }, Exception, 'a read-only one hands out none';
    my $r := @o[0].w; $r = 8;
    is @o[0].w, 8, ':= binds the rw container';
    my $s := @o[0].n;
    throws-like { $s = 1 }, Exception, ':= to a value';
    is @o[0].n, 3, 'which is unchanged';
    @o.map({ .list })[0].push(4);
    is @o[0].list.elems, 4, 'the array itself is handed out';
    sub f($o) is rw { $o.w }
    f(@o[1]) = 9;
    is @o[1].w, 9, 'the tail of an rw routine';
}

# A class whose accessor something else answers.
{
    class Q is P { method n { 'own' } }
    my @q = Q.new(n => 1), P.new(n => 2), Q.new(n => 3);
    is-deeply @q.map({ .n }).List, ('own', 2, 'own'), 'a method of a subclass';
    is-deeply @q.map({ (.n, 1) }).List, (('own', 1), (2, 1), ('own', 1)), 'in a list';
    is @q.max({ ~.n }).n, 'own', 'max through it';
    class D { has $.v; method v() { $!v + 100 } }
    is D.new(v => 1).v, 101, 'a declared method over the attribute';
    class R { has $.s = 5; method t { $.s }; method u { (self.s, $!s) } }
    is-deeply R.new.t, 5, '$.s at the end of a method';
    is-deeply R.new.u, (5, 5), 'self.s in a list';
    my $priv = class { has $!x = 1; method x { $!x + 1 } }.new;
    is ($priv, $priv).map({ .x }).sum, 4, 'a private attribute with a method of its name';
}

# A wrapped accessor.
{
    class W { has $.a }
    my @w = (1, 2).map({ W.new(a => $_) });
    is-deeply @w.map({ (.a, 0) }).List, ((1, 0), (2, 0)), 'before the wrap';
    W.^find_method('a').wrap(-> \s { 50 + callsame });
    is-deeply @w.map({ (.a, 0) }).List, ((51, 0), (52, 0)), 'after it';
    is @w.max(*.a).a, 52, 'max after it';
}

# Attributes that hold unusual values.
{
    class U { has $.v }
    my $stored = 3;
    my @u = U.new(v => $[1, 2]), U.new(v => { b => 1 }), U.new(v => Nil), U.new(v => Int), U.new;
    is-deeply @u[0, 0].map({ (.v, 1) }).map(*[0].elems).List, (2, 2), 'an itemized array';
    is-deeply @u[1, 1].map({ .v<b> }).List, (1, 1), 'a hash';
    ok @u.map({ .v })[3] === Int, 'a type object';
    is @u.map({ (.v, 1) }).elems, 5, 'undefined ones';
    class X { has $.p; submethod TWEAK { $!p := Proxy.new(FETCH => { $stored }, STORE => -> $, $n { $stored = $n }) } }
    my $x = X.new;
    is ($x, $x).map({ .p }).sum, 6, 'a Proxy bound to an attribute';
    is ($x, $x).map({ (.p, 1) })[1][0], 3, 'in a list';
}

# Pairs.
{
    my %h = a => 2, b => 1, c => 2;
    is-deeply %h.sort({ -.value, .key }).map(*.key).List, <a c b>, 'sort by -.value, .key';
    is-deeply %h.pairs.sort({ .key }).map({ (.value, .key) }).List, ((2, 'a'), (1, 'b'), (2, 'c')), '(.value, .key)';
    is-deeply %h.sort(*.key).map({ .key => .value }).List, ((a => 2), (b => 1), (c => 2)), '.key => .value';
    is %h.max(*.value).value, 2, 'max(*.value)';
    is %h.min({ .value }).key, 'b', 'min by .value';
    .value = 5 for %h.pairs;
    is %h.values.sum, 15, '.value is the container';
    throws-like { (a => 1).map({ .key })[0] = 3 }, Exception, '.key is a value';
    is-deeply (3 => 'x', 1 => 'y').map({ .key }).List, (3, 1), 'keys that are no strings';
}

# Key functions of min and max.
{
    is @o.max({ .m.chars, .n }).n, 3, 'a list of keys';
    is (1, -5, 3).max(*.abs), -5, 'a method of a number';
    is <pear fig>.min(*.chars), 'fig', 'a method of a string';
    throws-like { @o.max(-> Int $x { $x.n }) }, X::TypeCheck::Binding::Parameter, 'a typed parameter refuses';
    throws-like { @o.max({ die "key" }) }, X::AdHoc, message => 'key', 'an error in the key';
    my $calls = 0;
    @o.max({ $calls++; .n });
    is $calls, 3, 'one call for each element';
    is (Any, 3, 1).min({ $_ }), 1, 'undefined elements are left out';
    is-deeply @o.max({ when *.n == 2 { 99 }; default { .n } }).m, 'm2', 'a when in the key function';
    throws-like { @o.max({ .nope }) }, X::Method::NotFound, 'an unknown method';
}
done-testing;
