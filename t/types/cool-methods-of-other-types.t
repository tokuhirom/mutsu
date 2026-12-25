use v6;
use Test;

# Methods of the built-in types called on a value of another built-in type.

plan 12;

subtest 'unival and unimatch of a number that is no Int read its Int' => {
    plan 6;
    is 49.7.unival, 1, 'Rat';
    is 49e0.unival, 1, 'Num';
    is (1 xx 49).unival, 1, 'List: its number of elements';
    is '49'.unival, 4, 'a string is read by its first character';
    ok (1 xx 65).unimatch('Lu'), 'unimatch';
    throws-like { NaN.unival }, X::Numeric::CannotConvert;
}

subtest 'a normalization form reads the string of a list' => {
    plan 2;
    is-deeply (1, 2).NFC.list, '1 2'.NFC.list, 'List';
    is-deeply [65, 66].NFD.list, '65 66'.NFD.list, 'Array';
}

subtest 'expmod' => {
    plan 3;
    my enum Letter <a b c>;
    is True.expmod(2, 3), 1, 'Bool';
    is c.expmod(3, 5), 3, 'enum value';
    throws-like { 5.expmod('2', 3) }, X::TypeCheck::Binding::Parameter;
}

subtest 'a string range is a number too' => {
    plan 6;
    my $r = 'a' .. 'c';
    is-deeply $r.Num, 3e0, 'Num';
    is-deeply $r.Rat, 3.0, 'Rat';
    is-deeply $r.abs, 3, 'abs';
    is-deeply $r.floor, 3, 'floor';
    is-approx $r.sqrt, sqrt(3), 'sqrt';
    throws-like { $r.sum }, X::Str::Numeric;
}

subtest 'Hash and Map of a range' => {
    plan 5;
    is-deeply (1 .. 4).Hash, { 1 => 2, 3 => 4 }, 'Hash';
    is-deeply (1 .. 4).Map, Map.new((1 => 2, 3 => 4)), 'Map';
    is-deeply (2 .. 1).Hash, {}, 'empty';
    throws-like { (1 .. 3).Hash }, X::Hash::Store::OddNumber, message => /'Found 3'/;
    throws-like { (1 .. 1).Hash }, X::Hash::Store::OddNumber, message => /'Only saw: 1' $/;
}

subtest 'Hash and Map of a type object' => {
    plan 6;
    is-deeply Int.Hash, {}, 'Int.Hash';
    is-deeply Nil.Hash, {}, 'Nil.Hash';
    ok Map.Hash === Hash, 'Map.Hash';
    ok Hash.Map === Map, 'Hash.Map';
    throws-like { Int.Map }, X::Hash::Store::OddNumber, message => /"type object 'Int'"/;
    throws-like { Set.Map }, Exception, message => /'Cannot look up attributes in a Set type object'/;
}

subtest 'a hash cannot be filled from code alone' => {
    plan 5;
    my &code = sub { 1 };
    my $as-hash = /'Cannot use a Callable as the only argument to store in a Hash'/;
    throws-like { &code.Hash }, Exception, message => $as-hash;
    throws-like { my %h = &code }, Exception, message => $as-hash;
    throws-like { Hash.new(&code) }, Exception, message => $as-hash;
    throws-like { &code.Map }, Exception, message => /'store in a Map'/;
    my %h = &code, 1;
    is %h.elems, 1, 'two arguments are a key and its value';
}

subtest 'a Buf is the list of its numbers' => {
    plan 11;
    my $b = Buf.new(3, 1, 3);
    is-deeply $b.flat.List, (3, 1, 3), 'flat';
    is-deeply $b.unique.List, (3, 1), 'unique';
    is-deeply $b.repeated.List, (3,), 'repeated';
    is-deeply $b.Set, set(3, 1), 'Set';
    is-deeply $b.SetHash, SetHash.new(3, 1), 'SetHash';
    is-deeply $b.Mix, (3, 1, 3).Mix, 'Mix';
    is-deeply $b.classify(* > 1){True}.List, (3, 3), 'classify';
    ok 3 (elem) $b, '(elem)';
    ok $b (<=) set(1, 3, 5), '(<=)';
    is-deeply sort($b).List, (1, 3, 3), 'sort';
    is-deeply $b.reduce(&[+]), 3, 'reduce sees one value';
}

subtest 'reverse and values of one value' => {
    plan 8;
    my enum Letter <a b c>;
    is-deeply Int.reverse.List, (Int,), 'type object';
    is-deeply b.reverse.List, (b,), 'enum value';
    is (sub {}).reverse.elems, 1, 'code';
    is Nil.reverse.elems, 1, 'Nil';
    throws-like { List.reverse }, X::Parameter::InvalidConcreteness;
    throws-like { Supply.reverse }, X::Parameter::InvalidConcreteness;
    is-deeply 5.values, (5,), 'values is a List';
    is-deeply Date.new(2020, 1, 1).values, (Date.new(2020, 1, 1),), 'of a Date too';
}

subtest 'methods that return their invocant' => {
    plan 7;
    my enum Letter <a b c>;
    ok b.floor === b, 'floor of an enum value';
    ok b.round === b, 'round';
    ok b.conj === b, 'conj';
    is b.round(1).WHAT.^name, 'Int', 'round to a scale is an Int';
    is-deeply <7>.first, <7>, 'first of an allomorph';
    is-deeply <7>.item, <7>, 'item';
    is-deeply <7>.max, <7>, 'max';
}

subtest 'reduce of one value' => {
    plan 5;
    throws-like { (a => 1).reduce(&[+]) }, X::Multi::NoMatch;
    throws-like { Version.new('1.2').sum }, X::Multi::NoMatch;
    is-deeply ('5',).reduce(&[+]), 5, 'a string is numified';
    is-deeply ('5',).reduce(&[<]), True, 'a chain of one operand holds';
    is-deeply ('5',).reduce(&[max]), '5', 'max returns it';
}

subtest 'refused calls' => {
    plan 10;
    throws-like { Date.new(2020, 1, 1).fmt('%03d') }, X::Multi::NoMatch;
    throws-like { Any.fmt('%s') }, X::Multi::NoMatch;
    throws-like { (sub {}).fmt('%s') }, X::Multi::NoMatch;
    throws-like { Buf.new(1).fmt('%s') }, X::Multi::NoMatch;
    throws-like { (a => 1).split('') }, X::Multi::NoMatch;
    throws-like { Date.new(2020, 1, 1).split('-') }, X::Multi::NoMatch;
    throws-like { Date.new(2020, 1, 1).sin }, X::Method::NotFound;
    throws-like { Buf.new(1).codes }, X::Buf::AsStr;
    throws-like { Int.samecase('A') }, X::Multi::NoMatch;
    throws-like { Int.unival }, X::Multi::NoMatch, message => /'unival(Int:U: )'/;
}
