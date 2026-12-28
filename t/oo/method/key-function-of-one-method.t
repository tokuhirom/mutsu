# `*.m`, `{ .m }` and `-> $x { $x.m }` as the key function of sort, min, max,
# classify and categorize, over the kinds of element that answer a method.
use Test;

my @w = <pear fig apple kiwi>;
my @keys = *.chars, { .chars }, -> $x { $x.chars };
sub buckets(%h) { %h.sort(+*.key).map({ .key ~ ':' ~ .value.join(',') }).join(' ') }
for @keys.kv -> $i, &key {
    is-deeply @w.sort(&key).List, <fig pear kiwi apple>, "sort strings ($i)";
    is @w.max(&key), 'apple', "max ($i)";
    is @w.min(&key), 'fig', "min ($i)";
    is-deeply buckets(@w.classify(&key)), '3:fig 4:pear,kiwi 5:apple', "classify ($i)";
    is-deeply buckets(@w.categorize(&key)), '3:fig 4:pear,kiwi 5:apple', "categorize ($i)";
}

# Elements of several kinds in one list.
{
    my @m = 3, -4, 2.5, -1e0, 1/3, 10 ** 20, True;
    is-deeply @m.sort(*.abs).List, (1/3, -1e0, True, 2.5, 3, -4, 10 ** 20), 'numbers of every kind';
    is @m.max(*.abs), 10 ** 20, 'max';
    is-deeply ("b", 1, "a", 2.5).sort(*.Str).List, (1, 2.5, "a", "b"), 'strings and numbers';
    is-deeply ([1, 2, 3], (1,), [1, 2]).sort(*.elems).map(*.elems).List, (1, 2, 3), 'lists';
    is-deeply @w.sort(*.flip).List, <apple fig kiwi pear>.sort(*.flip).List, 'flip';
    is-deeply <10 9 8>.sort(*.Int).map(+*).List, (8, 9, 10), 'allomorphs';
    is-deeply @w.classify(*.substr(0, 1)).keys.sort.List, <a f k p>, 'a method with arguments';
}

# Objects, and a class with the method beside one with the attribute.
{
    class A { has $.v; has $.w is rw }
    class B { has $!z = 5; method v { $!z } }
    my @o = A.new(v => 9), B.new, A.new(v => 1);
    is-deeply @o.sort(*.v).map(*.v).List, (1, 5, 9), 'accessor and method';
    is @o.max(*.v).v, 9, 'max';
    is-deeply @o.classify(*.v).keys.map(+*).sort.List, (1, 5, 9), 'classify';
    is-deeply @o.classify(*.v, :as(*.^name)).sort(+*.key).map(*.value).List, (['A'], ['B'], ['A']), 'and :as';
    my @r = A.new(w => 2), A.new(w => 1);
    is-deeply @r.sort(*.w).map(*.w).List, (1, 2), 'an rw accessor';
    @r.classify(*.w){1}[0].w = 7;
    is @r[1].w, 7, 'the elements are the objects';
    throws-like { @o.sort(*.nope).elems }, X::Method::NotFound, 'no such method (sort)';
    throws-like { @o.max(*.nope) }, X::Method::NotFound, 'no such method (max)';
    throws-like { @o.classify(*.nope) }, X::Method::NotFound, 'no such method (classify)';
}

# A method added to a built-in type.
{
    use MONKEY-TYPING;
    is-deeply @w.sort(*.chars).head, 'fig', 'before';
    augment class Str { method last-letter { self.substr(*-1) } }
    is-deeply @w.sort(*.last-letter).List, <apple fig kiwi pear>, 'an augmented method';
    is @w.max(*.last-letter), 'pear', 'max by it';
}

# Pairs.
{
    my %h = a => 2, b => 1, c => 2;
    is-deeply %h.classify(*.value){2}.map(*.key).sort.List, <a c>, 'classify pairs by value';
    is-deeply %h.classify(*.value, :as(*.key)){1}, ['b'], 'and take the key';
    is %h.min(*.value).key, 'b', 'min';
}

# Lists as keys.
{
    my @l = (2, 'b'), (1, 'z'), (2, 'a'), (1,), (1, 'z', 0), (), (2, 1.5), (2, 'a', Nil);
    is-deeply @l.sort.map(*.elems).List, (0, 1, 2, 3, 2, 2, 3, 2), 'lists order by element, then by length';
    is-deeply ((1, 10), (1, 9), (0, 11)).sort.List, ((0, 11), (1, 9), (1, 10)), 'integers as integers';
    is-deeply ((1, '10'), (1, '9')).sort.List, ((1, '10'), (1, '9')), 'strings as strings';
    is (1, 2) cmp (1, 2), Same, 'equal';
    is (1, 2) cmp [1, 3], Less, 'a List and an Array';
    is (1, (2, 3)) cmp (1, (2, 4)), Less, 'nested';
    is (1, 2) cmp (1, 2, 0), Less, 'a prefix';
    is (1, 'a') cmp (1, 2), More, 'a string beside a number';
    is (1, NaN) cmp (1, 1), (NaN cmp 1), 'NaN';
    is-deeply @w.sort({ .chars, .flip }).List, <fig kiwi pear apple>, 'two keys';
    is-deeply @w.sort({ -.chars, $_ }).List, <apple kiwi pear fig>, 'one of them negated';
    is-deeply (3, 1, 2).sort({ $_ % 2, $_ }).List, (2, 1, 3), 'two integers';
}
# What the call does beyond the body.
{
    my &typed = -> $x --> Str { $x.chars };
    sub named($x --> Str) { $x.chars }
    for &typed, &named -> &f {
        throws-like { @w.sort(&f).elems }, X::TypeCheck::Return, 'the return type (sort)';
        throws-like { @w.max(&f) }, X::TypeCheck::Return, 'the return type (max)';
        throws-like { @w.classify(&f) }, X::TypeCheck::Return, 'the return type (classify)';
    }
    throws-like { @w.classify(-> $x --> Int { $x }) }, X::TypeCheck::Return, 'of a block that answers its argument';
    throws-like { @w.classify(-> Int $x { $x }) }, X::TypeCheck::Binding::Parameter, 'and its parameter';

    sub second($y, $x) { $x.chars }
    is-deeply @w.sort(&second.assuming(1)).List, <fig pear kiwi apple>, 'an assumed argument (sort)';
    is @w.min(&second.assuming(1)), 'fig', 'an assumed argument (min)';
    is buckets(@w.classify(&second.assuming(1))), '3:fig 4:pear,kiwi 5:apple', 'an assumed argument (classify)';
    sub first-of($x, $y) { $x.chars }
    is-deeply @w.sort(&first-of.assuming(*, 1)).List, <fig pear kiwi apple>, 'the second argument assumed';
    sub by-length($add, $a, $b) { $a.chars + $add <=> $b.chars + $add }
    is-deeply @w.sort(&by-length.assuming(1)).List, <fig pear kiwi apple>, 'a comparator with an assumed argument';
}

# Keys that are containers.
{
    my @p = b => 2, c => 1, a => 2;
    is @p.sort({ .value, .key }).map(*.key).join, 'cab', 'the value of a Pair, then its key';
    my ($x, $y) = 2, 1;
    is ([$x, 1], [$y, 5]).sort.map(*.[1]).join, '51', 'elements of arrays';
    my @c; @c[0] := $x; @c[1] := $y;
    is @c.sort.join, '12', 'bound elements';
}

# The element as its own key.
{
    my @n = 3, 1, 3, 2, 1;
    is @n.classify({ $_ }).sort(+*.key).map({ .key ~ ':' ~ .value.elems }).join(' '), '1:2 2:1 3:2', 'classify';
    is @n.classify(-> $x { $x }, :as({ $_ })).sort(+*.key).map({ .key ~ ':' ~ .value.sum }).join(' '), '1:2 2:2 3:6', 'and :as';
    is @n.max({ $_ }), 3, 'max';
    is @n.min(-> $x { $x }), 1, 'min';
    my %c = @n.classify({ $_ });
    %c<3>[0] = 9;
    is @n.join(' '), '3 1 3 2 1', 'the buckets have their own elements';
    is-deeply (<a b>, <a c>, <a b>).categorize({ $_ })<a>.elems, 3, 'categorize by each of the values';
    is <a b>.classify({ $_ }, :into(my %into)).keys.sort.join, 'ab', ':into';
}

# Pairs in their order.
is-deeply (b => 1, a => 2, a => 1, ab => 0).sort.List, (a => 1, a => 2, ab => 0, b => 1), 'pairs by name, then by value';
is (a => 1) cmp (a => 1), Same, 'equal pairs';
is (10 => 1) cmp (9 => 1), More, 'an integer key';
{
    my %h = b => 1, a => 2, 'B' => 3, 10 => 4, 9 => 5;
    is %h.sort.map(*.key).join(' '), '10 9 B a b', 'a hash by its keys';
    my %o{Any} = 10 => 1, 9 => 2, 2.5 => 3;
    is %o.sort.map(*.key).join(' '), '2.5 9 10', 'an object hash by its keys';
    is ('a' => 1) cmp (:a(2)), Less, 'equal keys: the values';
    is ('a' => 1) cmp ('b' => 0), Less, 'the key goes first';
}

done-testing;
