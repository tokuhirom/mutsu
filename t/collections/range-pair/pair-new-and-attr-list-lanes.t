use Test;

# `Pair.new(k, v)` and `@.attr` (`self.attr.list`) are answered by VM lanes;
# each case runs in a loop so the lane, not only the first full dispatch,
# produces the answer.

plan 16;

class M {
    has @.values;
    has @.idx;
    has int @.nat;
    method rules() {
        my @rules;
        for ^@.values.elems -> $j {
            @rules.push(Pair.new(($j, @.idx[$j]), @.values[$j]));
        }
        @rules
    }
    method grow($v) { @.values.push($v); @!values.elems }
}

my $m = M.new(values => <a b c>, idx => (10, 20, 30), nat => (1, 2));
is $m.rules.raku, '[(0, 10) => "a", (1, 20) => "b", (2, 30) => "c"]', 'Pair.new with a List key in a method loop';
is $m.grow('d'), 4, '@.attr hands out the attribute itself, a push lands in it';
is $m.values.elems, 4, 'and the attribute keeps the pushed element';
ok $m.values.list === $m.values, '.list of an Array is the Array';
nok $m.nat.list === $m.nat, '.list of a native array is a fresh List';
is $m.nat.list.WHAT.^name, 'List', 'whose type is List';

my @pairs = (^3).map: { Pair.new($_, $_ * 2) };
is @pairs.raku, '[0 => 0, 1 => 2, 2 => 4]', 'Pair.new with Int arguments in a map';

my $v = 1;
my @bound;
for ^2 { @bound.push: Pair.new('k', $v) }
@bound[0].value = 7;
is $v, 7, 'a variable passed as the value stays bound to it';

my @a = 1, 2;
is Pair.new(@a, @a).raku, '[1, 2] => [1, 2]', 'Array key and value';
is Pair.new(:key<a>, :value<b>).raku, ':a("b")', 'named form still works';
throws-like { Pair.new(1) }, X::Multi::NoMatch, 'one positional has no candidate';
throws-like { Pair.new(1, 2, 3) }, X::Multi::NoMatch, 'three positionals have no candidate';
is Pair.new(1, 2).WHAT.^name, 'Pair', 'the result is a Pair';

{
    my class Pair { has $.k; has $.v; method new($k, $v) { self.bless(:$k, :$v) } }
    my $p = Pair.new(1, 2);
    is $p.k, 1, 'a lexical class named Pair runs its own new';
}

my @lazy = 1 .. *;
ok @lazy.list.is-lazy, '.list of a lazy array stays lazy';
my $item = $[1, 2];
is $item.list.WHAT.^name, 'Array', '.list of an itemized Array is the Array';
