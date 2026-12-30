use v6;
use Test;

# A hyper or race sequence does not carry on the lazy mark of a source that
# ends, and `.flatmap` hands its callback the elements of a lazy array.

plan 47;

{
    my @b = lazy 1..4;
    is @b.hyper.elems, 4, '.hyper.elems of a lazy array';
    is @b.race.List.elems, 4, '.race.List.elems';
    is-deeply @b.hyper.List, (1, 2, 3, 4), '.hyper.List';
    is-deeply @b.hyper.map(* + 1).Array, [2, 3, 4, 5], '.hyper.map.Array';
    is @b.hyper.grep(* > 1).elems, 3, '.hyper.grep.elems';
    is @b.race.map(* + 1).sum, 14, '.race.map.sum';
    is @b.hyper.map(* + 1).max, 5, '.hyper.map.max';
    is @b.hyper.map(* + 1).tail, 5, '.hyper.map.tail';
    is-deeply @b.hyper.map(* + 1).reverse.List, (5, 4, 3, 2), '.hyper.map.reverse';
    is-deeply (|@b.hyper.map(* + 1), 9), (2, 3, 4, 5, 9), 'slipped into a list';
    is @b.hyper.serial.elems, 4, '.hyper.serial.elems';
    my @c = @b.hyper;
    is-deeply @c, [1, 2, 3, 4], 'assigned to an array';
    nok @c.is-lazy, 'which is not lazy';
    is-deeply @b.hyper.sort.List, (1, 2, 3, 4), '.hyper.sort';
}
{
    is (lazy 1..4).hyper.sum, 10, 'a lazy list';
    my $s = (1..4).lazy;
    is $s.hyper.List.elems, 4, 'a lazy Seq in a variable';
    nok (1..4).lazy.hyper.is-lazy, '.is-lazy';
}

# A source without an end is still read as far as asked.
{
    is-deeply (1..*).hyper.map(* + 1).head(3).List, (2, 3, 4), 'an endless range';
    my @a = lazy gather { loop { take $++ } };
    is-deeply @a.hyper.head(2).List, (0, 1), 'an array over an endless gather';
    is-deeply @a.race.map(* + 1)[^3], (1, 2, 3), 'and its .map';
    is (lazy gather { loop { take $++ } }).hyper.List[2], 2, 'an endless gather';
    my @i = lazy (1, * + 1 ... *);
    is-deeply @i.hyper.head(2).List, (1, 2), 'an endless sequence';
    my @z = lazy ((1..*) Z (2..*));
    is-deeply @z.hyper.head(1).List, ((1, 2),), 'an endless zip';
    my @r = lazy (1..*).rotor(2);
    is-deeply @r.hyper.head(1).List, ((1, 2),), 'an endless rotor';
}

{
    # A fresh array each time: one that was read to its end is not lazy.
    sub lazy-array() { my @a = (lazy (1, 2), 3); return-rw @a }
    is lazy-array().flatmap({ $_ }).raku, '($(1, 2), 3).lazy.Seq', '.flatmap keeps an item';
    is lazy-array().flatmap({ ($_, 1) }).raku, '($(1, 2), 1, 3, 1).lazy.Seq', 'also inside a list';
    is lazy-array().flatmap(-> \x { x }).raku, '($(1, 2), 3).lazy.Seq', 'a sigilless parameter';
    is lazy-array().flatmap(-> $x { $x }).raku, '($(1, 2), 3).lazy.Seq', 'a plain parameter';
    is lazy-array().flatmap({ .list }).raku, '(1, 2, 3).lazy.Seq', '.list of the topic';
    my @l = (lazy [1, 2], 3);
    is @l.flatmap({ $_ }).raku, '($[1, 2], 3).lazy.Seq', 'an array in the array';
}
{
    my @a = (lazy 1, 2, 3);
    @a.flatmap({ $_++ }).eager;
    is-deeply @a.List, (2, 3, 4), 'a callback writes to the elements';
    my @r = @a.flatmap(-> $x is rw { $x++; $x }).eager;
    is-deeply @r, [3, 4, 5], 'so does an `is rw` parameter';
    is-deeply @a.List, (3, 4, 5), 'in the array';
    my @e = (1..*).map({ ($_, 1) }).lazy;
    is @e.flatmap({ $_ }).head(2).raku, '($(1, 1), $(2, 1)).Seq', 'an endless array';
}

# What is not known to end is read only as far as asked.
{
    my class Counter does Iterator { has $.n = 0; method pull-one { $!n++ } }
    my $s = lazy Seq.new(Counter.new).map(* + 1);
    is-deeply $s.hyper.head(3).List, (1, 2, 3), 'a .map over an iterator';
    $s = lazy Seq.new(Counter.new).grep(* > 1);
    is-deeply $s.race.head(3).List, (2, 3, 4), 'a .grep over an iterator';
    my @a = lazy Seq.new(Counter.new).map(* + 1);
    is-deeply @a.hyper.map(* + 1).head(3).List, (2, 3, 4), 'an array over such a .map';
    $s = lazy ((1, 2), (3 .. Inf)).flat;
    is-deeply $s.hyper.head(4).List, (1, 2, 3, 4), 'an endless range below .flat';
    @a = lazy 1 .. *;
    is-deeply @a.skip(1).hyper.head(2).List, (2, 3), '.skip of an endless array';
    is-deeply @a.grep(* > 2).hyper.head(2).List, (3, 4), '.grep of it';
    is-deeply @a.kv.hyper.head(3).List, (0, 1, 1), '.kv of it';
    @a = lazy 1, 2;
    lives-ok { @a.map({ slip 1 .. * }).hyper.head(1) }, 'a callback that slips an endless list';
}
{
    my sub a() { my @a = lazy 1 .. 6; return-rw @a }
    is a().skip(1).hyper.elems, 5, '.skip of an array that ends';
    is a().rotor(2).hyper.elems, 3, '.rotor of it';
    is a().unique.hyper.elems, 6, '.unique of it';
    is a().grep(* > 2).hyper.elems, 4, '.grep of it';
    is a().flat.hyper.elems, 6, '.flat of it';
}
