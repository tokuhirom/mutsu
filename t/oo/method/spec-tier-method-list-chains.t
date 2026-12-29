# Chains of list methods without a block in a compiled method body
# (`%!h.keys.sort.join(',')`, `@!l.reverse.map({ ... }).sum`).
use Test;

plan 53;

class Lists {
    has @.l = 3, 1, 2, 3;
    has @.w = <b a c b>;
    has %.h = a => 1, b => 2, c => 3;
    method keys-joined()    { %!h.keys.sort.join(',') }
    method values-sum()     { %!h.values.sum }
    method values-max()     { %!h.values.max }
    method keys-count()     { %!h.keys.elems }
    method reversed()       { @!l.reverse.join(',') }
    method unique-count()   { @!w.unique.elems }
    method unique-sorted()  { @!w.unique.sort.join }
    method sorted()         { @!l.sort.join('') }
    method into-array()     { my @r = @!w.sort; @r }
    method keys-array()     { my @r = %!h.keys.sort; @r }
    method kv-count()       { @!l.kv.elems }
    method list-of-map()    { @!l.map(* * 2).List.elems }
    method map-reversed()   { @!l.map({ $_ * 2 }).reverse.join(' ') }
    method sorted-map()     { @!l.sort.map({ $_ * 2 }).join(' ') }
    method keys-grep()      { %!h.keys.grep({ $_ ne 'a' }).elems }
    method values-map()     { %!h.values.map({ $_ + 1 }).sum }
    method any-left()       { so %!h.keys.sort }
    method index-sum()      { @!l.keys.sum }
    method most()           { [max] @!l }
    method least()          { [min] @!l }
    method glued()          { [~] @!w }
    method most-doubled()   { [max] @!l.map({ $_ * 2 }) }
    method glued-keys()     { [~] %!h.keys.sort }
    method list-values()    { @!l.values.sum }
}

my $o = Lists.new;
sub hot(&f) { my $r; $r = f() for ^300; $r }

sub all-of($o, *%want) {
    for %want.sort(*.key) -> $w {
        my $name = $w.key;
        is-deeply hot({ $o."$name"() }), $w.value, $name;
    }
}
all-of $o,
    keys-joined => 'a,b,c', values-sum => 6, values-max => 3, keys-count => 3,
    reversed => '3,2,1,3', unique-count => 3, unique-sorted => 'abc', sorted => '1233',
    into-array => ['a', 'b', 'b', 'c'], keys-array => ['a', 'b', 'c'], kv-count => 8,
    list-of-map => 4, map-reversed => '6 4 2 6', sorted-map => '2 4 6 6', keys-grep => 2,
    values-map => 9, any-left => True, index-sum => 6, list-values => 9,
    most => 3, least => 1, glued => 'bacb', most-doubled => 6, glued-keys => 'abc';

# Nothing in the lists.
my $none = Lists.new(l => [], w => [], h => {});
all-of $none, keys-joined => '', values-sum => 0, reversed => '', unique-count => 0, any-left => False, most => -Inf, least => Inf, glued => '';

my $nums = Lists.new(l => [1.5e0, -2e0, 7e0], w => ['x', 1, 2.5]);
all-of $nums, most => 7e0, least => -2e0, glued => 'x12.5';
ok hot({ Lists.new(l => [1, NaN]).most }).isNaN, 'NaN among the numbers';
is hot({ Lists.new(l => [2, 1.5e0]).most }), 2, 'an Int and a Num';
is hot({ Lists.new(l => <b a>).most }), 'b', 'strings';
is hot({ Lists.new(w => ["e", "\x[301]"]).glued }).chars, 1, 'parts that compose';

# The attributes change between calls.
$o.l.push(0);
$o.h<d> = 10;
is $o.sorted, '01233', 'a longer list';
is $o.keys-joined, 'a,b,c,d', 'another key';
is $o.values-sum, 16, '... and its value';
my @copy = $o.into-array;
@copy[0] = 'z';
is $o.w.join, 'bacb', 'the declared array holds copies';

# Kinds that order or compare through a method.
class Weight {
    has $.g;
    method Str() { "{$!g}g" }
    method Numeric() { $!g }
}
my @weights = (3, 1, 2).map({ Weight.new(g => $_) });
my $w = Lists.new(l => @weights, h => { x => @weights[0], y => @weights[1] });
is hot({ $w.sorted }), '1g2g3g', 'objects with a Str of their own';
is hot({ $w.reversed }), '2g,1g,3g', '... reversed';
is hot({ $w.values-sum }), 4, '... summed';
is hot({ $w.kv-count }), 6, '... counted';
my $mixed = Lists.new(l => [10, '9', 1.5]);
is hot({ $mixed.sorted }), '1.5109', 'numbers and strings together';
my $nested = Lists.new(l => [[1, 2], [3]]);
is hot({ $nested.reversed }), '3,1 2', 'lists in a list';

# An object hash, a Map and a lazy list.
class Keyed {
    has %.h{Int} = 10 => 'a', 9 => 'b';
    method keys-joined() { %!h.keys.sort.join(',') }
}
is hot({ Keyed.new.keys-joined }), '9,10', 'typed keys sort as what they are';
class Lazy {
    has @.l = lazy 1 ... *;
    method some() { my @r = @!l.map(* * 2).head(3); @r }
}
is-deeply Lazy.new.some, [2, 4, 6], 'a lazy list';

# A list method that is replaced.
{
    use MONKEY-TYPING;
    class Sorted is Array { method sort() { ('own',) } }
    my $s = Lists.new;
    $s.l = 1, 2;
    is $s.sorted, '12', 'before';
    my $own = class { has $.l; method go() { $!l.sort.join('') } }.new(l => Sorted.new(2, 1));
    is hot({ $own.go }), 'own', 'a subclass with a sort of its own';
}
