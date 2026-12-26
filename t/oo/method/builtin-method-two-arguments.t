use v6;
use Test;

# Built-in methods called with two arguments (#24485): the calls that no
# candidate of Rakudo takes are refused, and those it takes are answered.

plan 13;

sub refused(&call, Str:D $method, Str:D $name) {
    my $error = do { my $r = try { call().raku }; $! };
    ok $error ~~ X::Multi::NoMatch && $error.message.contains("caller $method\("), $name
        or diag $error.defined ?? "$error.^name(): $error.message()" !! "no error";
}

my $pair = 2 => 1;

subtest 'more positional arguments than any candidate has', {
    plan 12;
    refused { (1, 2, 3)."$_"(2, 3) }, $_, "List.$_" for <tail first grep max min minmax batch unique repeated>;
    refused { (1, 2).Set.unique(2) }, 'unique', 'Set.unique';
    refused { 5.chop(1, 2) }, 'chop', 'Int.chop';
    throws-like { "a".samecase("A", "B") }, Exception, message => /'Too many positionals'/, 'Str.samecase';
}

subtest 'a block, a routine or a pair is no text', {
    plan 14;
    for <contains starts-with index indices match split comb> -> $method {
        refused { "abc"."$method"({ 1 }) }, $method, "$method with a block";
        refused { "abc"."$method"($pair) }, $method, "$method with a pair";
    }
}

subtest 'a block is no number', {
    plan 6;
    refused { "abc".chop({ 1 }) }, 'Int', 'chop';
    refused { "abc".indent({ 1 }) }, 'Int', 'indent';
    refused { (1, 2).roll({ 1 }) }, 'Numeric', 'roll';
    refused { 5.polymod({ 1 }) }, 'Real', 'polymod';
    refused { (1, 2, 3).rotor({ 1 }) }, 'Real', 'rotor';
    refused { (1, 2, 3).slice({ 1 }) }, 'Numeric', 'slice';
}

subtest 'what these still take', {
    plan 9;
    is "abc".substr({ 1 }), 'bc', 'substr with a block';
    is "  abc".indent(*), 'abc', 'indent with a Whatever';
    is-deeply (1, 2, 3).tail(*).List, (1, 2, 3), 'tail with a Whatever';
    is-deeply (1, 2, 3).head(* - 1).List, (1, 2), 'head with a WhateverCode';
    is-deeply (1, 2, 3).rotor(1 => 1).List, ((1,), (3,)), 'rotor with a pair';
    is-deeply (1, 2, 3).slice(1, 2).List, (2, 3), 'slice with two indices';
    is-deeply (1, 2, 3).max({ -$_ }), 1, 'max with a block';
    is-deeply (1, 2, 3).first(2, :k), 1, 'first with a named argument';
    is "abc".subst("b", { "x" }), 'axc', 'subst with a block as the replacement';
}

subtest 'slice reads no index after one past the end', {
    plan 3;
    is-deeply 5.slice(2, "b").List, (), 'one value';
    is-deeply %(a => 1).slice(2, *).List, (), 'a hash';
    refused { (3, 1, 2).slice(2, *).List }, 'Numeric', 'a list that is long enough';
}

subtest 'tree', {
    plan 5;
    refused { (1, 2).tree(1, 2) }, 'tree', 'a list with two numbers';
    refused { 5.tree(2, 2) }, 'tree', 'a number with two numbers';
    refused { Int.tree(2) }, 'tree', 'a type object with one';
    is-deeply (1, (2, 3)).tree(1), (1, (2, 3)), 'a depth';
    is ((1, 2), (3, 4)).tree(*.join("|"), *.join(",")), '1,2|3,4', 'a closure for each level';
}

subtest 'map takes one callback', {
    plan 2;
    throws-like { (1, 2).map(3, 4) }, X::Cannot::Map, using => "'3, 4'", 'two numbers';
    throws-like { [1, 2].map({ $_ }, "x") }, X::Cannot::Map, message => /'"x"'/, 'a block and a string';
}

subtest 'polymod', {
    plan 8;
    is-deeply 5.polymod(2..3).List, (1, 2, 0), 'a range gives its elements';
    is-deeply 5.polymod((1, 2), 2).List, (1, 0, 1), 'a list among others is its length';
    is-deeply 100.polymod((3, 4), 5).List, (0, 0, 10), 'two lengths';
    is-deeply 7.polymod($(3, 4)).List, (1, 3), 'an item is its length';
    is-deeply 100.polymod(2..4).List, (0, 2, 0, 4), 'a range of three';
    refused { 2.5e0.polymod(2, *) }, 'Numeric', 'a Whatever after a number';
    is-deeply 100.polymod(7, 2 xx *).List, (2, 14), 'a lazy list among others ends it';
    is-deeply 5.polymod(1).List, (5,), 'a divisor of one';
}

subtest 'classify-list and categorize-list', {
    plan 4;
    my %h;
    refused { %h.classify-list(5, 1, 2) }, 'classify-list', 'a number';
    refused { %h.categorize-list("a", 1, 2) }, 'categorize-list', 'a string';
    throws-like { bag(1).classify-list(5, 1) }, X::Immutable, 'an immutable Bag';
    is-deeply %h.classify-list({ $_ %% 2 ?? "even" !! "odd" }, 1, 2, 3).<odd>, [1, 3], 'a block';
}

subtest 'new and from-args of a value', {
    plan 5;
    is-deeply (1..5).new(2, 3), 2..3, 'a Range';
    is-deeply ("a".."c").new("b", "c", :excludes-min), "b"^.."c", 'with a named argument';
    is-deeply \(1).from-args(2, 3), \(2, 3), 'a Capture';
    is-deeply Capture.from-args(2, 3, :a), \(2, 3, :a), 'the type object';
    is-deeply Capture.from-args(), \(), 'no argument';
}

subtest 'arguments that are not coerced', {
    plan 5;
    throws-like { 5.expmod((1, 2), 2) }, X::TypeCheck::Binding::Parameter, 'base of expmod';
    throws-like { 5.expmod(2, 2.5) }, X::TypeCheck::Binding::Parameter, 'mod of expmod';
    is 5.expmod(3, 7), 6, 'expmod of two Ints';
    refused { "b".unimatch("Ll", 5) }, 'unimatch', 'unimatch with a number';
    refused { 5.base($pair) }, 'base', 'base with a pair';
}

subtest 'writing to a Buf', {
    plan 6;
    my sub buf { Buf.new(1, 2, 3) }
    is-deeply buf.write-uint8(0, -1), Buf.new(255, 2, 3), 'a negative number wraps';
    is-deeply buf.write-uint8(0, 300), Buf.new(44, 2, 3), 'a large number is cut';
    is-deeply buf.write-uint8(<1>, 7), Buf.new(1, 7, 3), 'an offset given as an IntStr';
    dies-ok { buf.write-uint64(0, 2**64) }, 'a number too large for a native one';
    dies-ok { buf.write-bits(0, 3, "b") }, 'a string for the bits';
    dies-ok { buf.write-uint8("b", 1) }, 'a string for the offset';
}

subtest 'subbuf-rw takes what subbuf takes', {
    plan 3;
    refused { Buf.new(1, 2, 3).subbuf-rw(2, "b") }, 'subbuf', 'a string';
    refused { Buf.new(1, 2, 3).subbuf-rw(2, (1, 2)) }, 'subbuf', 'a list';
    is-deeply Buf.new(1, 2, 3).subbuf-rw(1, 1), Buf.new(2), 'a number';
}
