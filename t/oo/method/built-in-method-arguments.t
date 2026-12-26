use Test;

# #24403: an argument no candidate of a built-in method takes is refused, and a
# list given for a number or a string is coerced.

plan 9;

subtest 'only something that can be called' => {
    plan 13;
    throws-like { 5.max(2) }, X::Multi::NoMatch, message => /'max(Int:D: Int:D)'/, 'max';
    throws-like { (3, 1).min("b") }, X::Multi::NoMatch, 'min';
    throws-like { (3, 1).minmax(2) }, X::Multi::NoMatch, 'minmax';
    throws-like { (3, 1).reduce(2) }, X::Multi::NoMatch, message => /'reduce(List:D: Int:D)'/, 'reduce';
    throws-like { 5.produce(2) }, X::Multi::NoMatch, 'produce';
    throws-like { 5.duckmap(2) }, X::Multi::NoMatch, 'duckmap';
    throws-like { [1, 2].deepmap(2) }, X::Multi::NoMatch, 'deepmap';
    throws-like { [1, 2].flatmap(2) }, X::Multi::NoMatch, 'flatmap';
    throws-like { {a => 1}.max(2) }, X::Multi::NoMatch, 'a Hash';
    throws-like { Supply.from-list(1, 2).max(2) }, X::TypeCheck::Binding::Parameter, 'a Supply';
    is (-3, 2).max(&abs), -3, 'a routine';
    is (-3, 2).max(*.abs), -3, 'a WhateverCode';
    my $by = -> $x { -$x };
    is (3, 1).max($by), 1, 'a block in a variable';
}

subtest 'a method of the program keeps its own arguments' => {
    plan 4;
    my class Own { method max($x) { "own $x" }; method index($x) { "at $x.^name()" } }
    is Own.new.max(2), 'own 2', 'max';
    is Own.new.index(*), 'at Whatever', 'index';
    my class Plain { }
    throws-like { Plain.new.max(2) }, X::Multi::NoMatch, message => /'max(Plain:D: Int:D)'/,
        'the inherited max';
    throws-like { Plain.new.clone(2) }, X::Multi::NoMatch, 'the inherited clone';
}

subtest 'a Whatever is no text and no number' => {
    plan 12;
    throws-like { 5.index(*) }, X::Multi::NoMatch, message => /'index(Int:D: Whatever:D)'/, 'index';
    throws-like { "a".contains(*) }, X::Multi::NoMatch, 'contains';
    throws-like { "a".starts-with(*) }, X::Multi::NoMatch, 'starts-with';
    throws-like { "a".index("a", *) }, X::Multi::NoMatch, 'as a position';
    throws-like { "a".split(*) }, X::Multi::NoMatch, 'split';
    throws-like { "a".subst(*, "b") }, X::Multi::NoMatch, 'subst';
    throws-like { "abc".chop(*) }, X::Multi::NoMatch, message => /'Int(Whatever:D: )'/, 'chop';
    throws-like { 5.log(*) }, X::Multi::NoMatch, 'log';
    throws-like { 5.exp(*) }, X::Multi::NoMatch, 'exp';
    throws-like { 5.round(*) }, X::Coerce::Impossible, 'round';
    throws-like { (1, 2).rotate(*) }, X::TypeCheck::Binding::Parameter, 'rotate';
    is (1, 2, 3).head(*).elems, 3, 'head takes it';
}

subtest 'a list is its number of elements' => {
    plan 9;
    is 5.head((1, 2)), 5, 'head';
    is (1..9).head(1..3), (1, 2, 3), 'head of a Range';
    is (3, 1, 2).rotate((1, 2)), (2, 3, 1), 'rotate';
    is 5.round((1, 2)), 6, 'round';
    is "abc".chop((1, 2)), 'a', 'chop';
    is "abc".chop({a => 1}), 'ab', 'chop by a Hash';
    is "abcdef".substr(0, (1, 2)), 'ab', 'the length of substr';
    is "a".indent((1, 2)), '  a', 'indent';
    is 5.base((1, 2)), '101', 'base';
}

subtest 'a list is its text' => {
    plan 4;
    is (1, 2).join((3, 4)), '13 42', 'join';
    is "abc".samecase(<A b>), 'Abc', 'samecase';
    is "a1 2".chomp((1, 2)), 'a', 'chomp';
    is 5.samemark((1, 2)), '5', 'samemark';
}

subtest 'text methods of every Cool' => {
    plan 5;
    is 51.chomp(1), '5', 'chomp of an Int';
    is (1, 2).chomp(2), '1 ', 'chomp of a List';
    is (1..3).samespace("a b"), '1 2 3', 'samespace of a Range';
    is "a/b".IO.samespace("a"), 'a/b', 'samespace of a path';
    is (1, 2).Seq.samespace("a\tb"), "1\t2", 'samespace of a Seq';
}

subtest 'names of properties and methods' => {
    plan 5;
    throws-like { 5.uniprop(2) }, X::Multi::NoMatch, message => /'uniprop(Int:D: Int:D)'/, 'uniprop';
    throws-like { "a".uniprops(2) }, X::Multi::NoMatch, 'uniprops';
    throws-like { "a".unimatch(2) }, X::Multi::NoMatch, 'unimatch';
    is "a".uniprop("Script"), 'Latin', 'a name';
    dies-ok { 5.can(2) }, 'can';
}

subtest 'a test of classify' => {
    plan 5;
    throws-like { (1, 2).classify(2) }, X::Multi::NoMatch, 'an Int';
    throws-like { (1, 2).categorize("b") }, X::Multi::NoMatch, 'a Str';
    is-deeply (1, 2).classify(* %% 2).keys.sort, (False, True), 'code';
    is-deeply (0, 1).classify(<a b>)<b>, [1], 'a list';
    is-deeply (0, 1).classify({0 => "x", 1 => "y"})<x>, [0], 'a Hash';
}

subtest 'dates' => {
    plan 8;
    my $date = Date.new("2024-02-29");
    throws-like { $date.earlier(2) }, X::Multi::NoMatch, message => /'earlier(Date:D: Int:D)'/, 'earlier';
    throws-like { DateTime.new(0).later("b") }, X::Multi::NoMatch, 'later';
    throws-like { $date.later((1, 2)) }, Exception, message => /'Can not use a 1 as a time unit'/, 'a list of numbers';
    is $date.earlier((days => 2, months => 1)), '2024-01-27', 'a list of units';
    is $date.later(:2days), '2024-03-02', 'a named unit';
    dies-ok { $date.yyyy-mm-dd(2) }, 'a separator that is no string';
    throws-like { Date.new((1, 2)) }, X::Multi::NoMatch, 'a Date from a list';
    throws-like { DateTime.new(*) }, X::Multi::NoMatch, 'a DateTime from a Whatever';
}
