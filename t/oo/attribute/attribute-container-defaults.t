use Test;

# An `@`, `%` or `$` attribute whose default is a list or a hash: each object
# gets a container of its own, whatever way the object is made.

plan 68;

class Lists {
    has @.two = 1, 2;
    has @.none = ();
    has @.brackets = [];
    has @.filled = [3, 4];
    has @.words = <a b c>;
    has @.one = 7;
    has @.mixed = 1.5, 'x', True;
    has %.pair = a => 1;
    has %.pairs = :a(1), :b(2);
    has %.empty = ();
    has %.braces = {};
    has $.list = (1, 2);
    has $.array = [1, 2];
    has $.hash = { a => 1 };
}

for 1, 2 -> $round {
    my $o = Lists.new;
    is-deeply $o.two, [1, 2], "two values ($round)";
    is-deeply $o.none, [], "an empty list ($round)";
    is-deeply $o.brackets, [], "an empty array ($round)";
    is-deeply $o.filled, [3, 4], "an array ($round)";
    is-deeply $o.words, ['a', 'b', 'c'], "words ($round)";
    is-deeply $o.one, [7], "one value ($round)";
    is-deeply $o.mixed, [1.5, 'x', True], "mixed values ($round)";
    is-deeply $o.pair, {a => 1}, "a pair ($round)";
    is-deeply $o.pairs, {a => 1, b => 2}, "pairs ($round)";
    is-deeply $o.empty, {}, "an empty hash ($round)";
    is-deeply $o.braces, {}, "braces ($round)";
    is-deeply $o.list, (1, 2), "a list in a scalar ($round)";
    is-deeply $o.array, [1, 2], "an array in a scalar ($round)";
    is-deeply $o.hash, {a => 1}, "a hash in a scalar ($round)";
    # What this object does to its containers must not show in the next one.
    $o.two.push(3);
    $o.two[0] = 9;
    $o.none.push(1);
    $o.words.shift;
    $o.pair<b> = 2;
    $o.pair<a>++;
    $o.pairs<a>:delete;
    $o.empty<x> = 1;
    $o.array.push(3);
    $o.hash<a> = 5;
    is-deeply $o.two, [9, 2, 3], "the object changes its own array ($round)";
    is-deeply $o.pair, {a => 2, b => 2}, "the object changes its own hash ($round)";
}

is Lists.new.two.^name, 'Array', 'an @ attribute holds an Array';
is Lists.new.pair.^name, 'Hash', 'a % attribute holds a Hash';
is Lists.new.list.^name, 'List', 'a $ attribute keeps the List';
nok Lists.new.two === Lists.new.two, 'two objects have two arrays';
is Lists.new.raku, Lists.new.raku, 'two new objects look the same';
is Lists.new(two => (5, 6)).two, '5 6', 'an argument replaces the default';
is Lists.new(pair => {z => 1}).pair.keys, 'z', 'the same for a hash';
is Lists.new(two => ()).two.elems, 0, 'an empty argument replaces it too';

# Typed containers.
class Typed {
    has Int @.ints = 1, 2;
    has Str %.names = a => 'x';
    has Int @.bare;
    has Int @.given;
}
for 1, 2 -> $round {
    my $o = Typed.new(given => (4, 5));
    is-deeply $o.ints.of, Int, "the element type of the default ($round)";
    is $o.ints, '1 2', "its values ($round)";
    is-deeply $o.names.of, Str, "the value type of a hash ($round)";
    is-deeply $o.bare.of, Int, "the element type without a default ($round)";
    is-deeply $o.given.of, Int, "the element type of an argument ($round)";
    dies-ok { $o.ints.push('x') }, "a wrong value is refused ($round)";
    dies-ok { $o.bare.push('x') }, "by the empty array too ($round)";
    $o.ints.push(3);
    $o.given.push(6);
}
my Int @source = 1, 2;
my $copy = Typed.new(given => @source);
$copy.given.push(3);
is @source, '1 2', 'the array given as an argument is copied';
throws-like { Typed.new(given => ('x',)) }, X::TypeCheck, 'an argument of the wrong type dies';

class Wrong { has Int @.bad = 'x', 'y' }
throws-like { Wrong.new }, X::TypeCheck, 'a default of the wrong type dies';
throws-like { Wrong.new }, X::TypeCheck, 'on every construction';

# Defaults that are computed.
my $calls = 0;
class Computed {
    has $.n = 3;
    has @.nested = [1, 2], [3, 4];
    has @.upto = ^3;
    has @.copies = 0 xx $!n;
    has @.called = ($calls++, 'x');
    has %.table = (1 .. 3).map({ $_ => $_ * 2 });
}
my $first = Computed.new;
$first.nested[0].push(9);
my $second = Computed.new(n => 1);
is-deeply $second.nested, [[1, 2], [3, 4]], 'nested arrays are not shared';
is $second.upto, '0 1 2', 'a range';
is $second.copies.elems, 1, 'a default that reads another attribute';
is $second.called[0], 1, 'a computed default runs once per object';
is $second.table<3>, 6, 'a hash from a computed list';
is $calls, 2, 'and no more often';

# Other ways to make the object.
class Blessed {
    has @.l = 1, 2;
    has $.x;
    method new($x) { self.bless(:$x) }
}
Blessed.new(1).l.push(3);
is Blessed.new(2).l, '1 2', 'through bless';
class Tweaked { has @.l = 1, 2; submethod TWEAK { @!l.push(3) } }
Tweaked.new;
is Tweaked.new.l, '1 2 3', 'before TWEAK';
class Child is Blessed { has @.m = 'c', 'd' }
is Child.new(1).l ~ Child.new(1).m, '1 2c d', 'with a parent';
is Tweaked.new.clone.l, '1 2 3', 'and cloned';
