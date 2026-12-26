use Test;

# Blocks whose parameters take the argument apart, called by hand and by
# .map/.grep/.sort/.first, each often enough to run on every call path.

plan 48;

my @p = [1, 2], [3, 4], [5, 6];
my @n = [1, [2, 3]], [4, [5, 6]];
my @l = [1, [2, 3, 4]], [5, [6]];

is-deeply @p.map(-> ($a, $b) { $a + $b }).List, (3, 7, 11), '.map of two parts';
is-deeply @p.map(-> [$a, $b] { $b }).List, (2, 4, 6), '.map of a bracketed pattern';
is-deeply @p.grep(-> ($a, $b) { $b > 2 }).List, ([3, 4], [5, 6]), '.grep answers the elements';
is-deeply @p.sort(-> ($a, $b) { -$b }).List, ([5, 6], [3, 4], [1, 2]), '.sort by a part';
is-deeply @p.first(-> ($a, $b) { $a == 3 }), [3, 4], '.first by a part';
is-deeply @p.map(-> ($a, $b) { next if $a == 3; $b }).List, (2, 6), 'next in the block';
is-deeply @p.map(-> ($a, $b) { last if $a == 3; $b }).List, (2,), 'last in the block';
is-deeply @p.map(-> ($a, $b), ($c, $d) { $d }).head(1).List, (4,), 'two patterns take two elements';
is-deeply @p.kv.map(-> $i, ($a, $b) { "$i$a$b" }).List, ('012', '134', '256'), 'a plain parameter before a pattern';

is-deeply @n.map(-> ($a, ($b, $c)) { $a + $b + $c }).List, (6, 15), 'a nested pattern';
is-deeply ([1, [2, [3, 4]]],).map(-> ($a, ($b, ($c, $d))) { "$a$b$c$d" }).List, ('1234',), 'nested twice';
is-deeply ([[1, 2], [3, 4]],).map(-> (($a, $b), ($c, $d)) { "$a$b$c$d" }).List, ('1234',), 'two nested patterns';

is-deeply @l.map(-> ($a, @b) { $a + @b.elems }).List, (4, 6), 'an array part';
is-deeply @l.map(-> ($a, @b) { @b[0] }).List, (2, 6), 'an element of it';
is-deeply ([1, { x => 2 }],).map(-> ($a, %h) { %h<x> }).List, (2,), 'a hash part';
{
    my @m = [1, [2, 3]],;
    @m.map(-> ($a, @b) { @b.push: 9 }).sink;
    is-deeply @m[0][1], [2, 3, 9], 'an array part is the element itself';
    my &push-it = -> ($a, @b) { @b.push: 8 };
    push-it(@m[0]) for ^3;
    is @m[0][1].elems, 6, 'as it is when called by hand';
}

my &nest = -> ($a, ($b, $c)) { "$a-$b-$c" };
my @got;
@got.push: nest((1, (2, 3))) for ^3;
is-deeply @got, ['1-2-3' xx 3], 'a nested pattern called by hand';
@got = ();
my &agg = -> $x, ($a, @b), $y { "$x $a @b[] $y" };
@got.push: agg(0, (1, [2, 3]), 4) for ^3;
is-deeply @got, ['0 1 2 3 4' xx 3], 'an array part between plain parameters';

for ^2 {
    throws-like { @p.map(-> ($a, $b, $c) { $a }).sink }, Exception, 'too few elements';
    throws-like { @p.map(-> ($a) { $a }).sink }, Exception, 'too many elements';
    throws-like { nest((1, (2, 3, 4))) }, Exception, 'too many elements of a nested pattern';
    throws-like { agg(0, (1, 2), 4) }, X::TypeCheck::Binding::Parameter, 'a scalar for an array part';
}

is-deeply ((1, 2) => 3, (4, 5) => 6).map(-> (:key(($a, $b)), :$value) { $a + $b + $value }).List, (6, 15), 'patterns in the parts of a Pair';
is-deeply @p.map(-> ($a, $b = 7) { $b }).List, (2, 4, 6), 'an optional part';
is-deeply ((1, 2, 3), (4, 5)).map(-> ($a, *@r) { @r.elems }).List, (2, 1), 'a slurpy part';
is-deeply ('a'..'c').rotor(2 => -1).map(-> ($a, $b) { $a ~ $b }).List, <ab bc>, 'elements that are Lists';
{
    my $a = 'outer';
    @p.map(-> ($a, $b) { $a }).sink;
    is $a, 'outer', 'the outer variable of the same name is untouched';
    is-deeply @p.map(-> ($x, $b) { $a }).List, ('outer' xx 3).List, 'and is read when no part shadows it';
}
is-deeply @p.map(-> ($a, $b) { my $s = $a; $s += $b; -> { $s } }).map({ .() }).List, (3, 7, 11), 'a closure over the parts';

my @kv = (a => 1), (b => 2), (c => 3);
is-deeply @kv.map(-> (:$key, :$value) { "$key$value" }).List, <a1 b2 c3>, 'the parts of a Pair';
is-deeply @kv.map(-> (:$value, :$key) { "$key$value" }).List, <a1 b2 c3>, 'in the other order';
is-deeply @kv.grep(-> (:$key, :$value) { $value > 1 }).List, (b => 2, c => 3), '.grep by a part of a Pair';
is-deeply @kv.sort(-> (:$key, :$value) { -$value }).map(*.key).List, <c b a>, '.sort by a part of a Pair';
is-deeply { a => 1, b => 2 }.map(-> (:$key, :$value) { $value }).sort.List, (1, 2), '.map over a Hash';
is-deeply @kv.kv.map(-> $i, (:$key, :$value) { "$i$key" }).List, <0a 1b 2c>, 'after a plain parameter';
is-deeply ((a => [1, 2]), (b => [3])).map(-> (:$key, :@value) { @value.elems }).List, (2, 1), 'an array part of a Pair';
is-deeply ({ keys => 1, values => 2 }, { keys => 3, values => 4 }).map(-> (:$keys, :$values) { $keys + $values }).List,
    (3, 7), 'the elements of a Hash';
is-deeply ((5 => 6), (7 => 8)).map(-> (:$key, :$value) { $key + $value }).List, (11, 15), 'Pairs whose keys are no Str';
is-deeply ({ a => 1, b => 2 }, { a => 3 }).map(-> (:$a, :$b) { $b // 'none' }).List, (2, 'none'), 'an element that is absent';
{
    my $v = 1;
    my @alias = (k => $v), (k => $v);
    is-deeply @alias.map(-> (:$key, :$value) { $v++; $value }).List, (1, 2), 'a part is the value the variable had';
}
throws-like { @kv.map(-> (:$key) { $key }).sink }, Exception, 'a part of a Pair no parameter takes';
throws-like { @kv.map(-> (:$key, :$other) { $key }).sink }, Exception, 'nor one of another name';
throws-like { @kv.map(-> (:$key, :$value) { $value = 9 }).sink }, Exception, 'the parts are read-only';
