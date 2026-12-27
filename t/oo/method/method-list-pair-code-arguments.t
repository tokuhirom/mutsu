use v6;
use Test;

# What the core methods make of a list, a pair or a block among their
# arguments (#25115).

subtest 'classify: the first answer says how deep the buckets lie' => {
    my %flat := (1, 2, 3).classify(* %% 2);
    is-deeply %flat{False}, $[1, 3], 'a plain answer names one bucket';
    my %nested := (1, 2).classify({ ($_, "x") });
    is-deeply %nested{1}<x>, $[1], 'a list names a bucket in a bucket';
    throws-like { (1, 2).classify({ $_ == 1 ?? 1 !! (1, 2) }) }, Exception,
        'a deeper answer after a plain one', message => /'Mixed-level classification'/;
    throws-like { (1, 2).classify({ $_ == 1 ?? (1, 2) !! 1 }) }, Exception,
        'a plain answer after a deeper one', message => /'Mixed-level classification'/;
}

subtest 'categorize: a list names several categories' => {
    my %c := (1, 2).categorize({ ($_, "x") });
    is-deeply %c<x>, $[1, 2], 'each value is filed under every category';
    is-deeply %c{2}, $[2], 'and under its own';
    throws-like { (1, 2).categorize({ $_ == 1 ?? (("a",),) !! "b" }) }, X::Invalid::ComputedValue,
        'a plain category after a nested one', message => /'Mixed-level classification'/;
    is-deeply (1, 2).classify({ $_ == 1 ?? ("a",) !! "b" }).{"a"}, $[1],
        'classify takes a plain answer for a path of one key';
}

subtest 'deepmap and nodemap' => {
    is array[int].new(1, 2).deepmap(* + 1).^name, 'array[int]', 'a native array stays one';
    is array[int].new(1, 2).deepmap({ Int }).^name, 'List', 'unless it cannot hold a result';
    is-deeply set(1, 2).nodemap({ $_ === True }), set(1, 2), 'a Set hands its block True';
}

subtest 'flat' => {
    is-deeply ((1, (2, 3)), 4).flat((9,)).List, (1, (2, 3), 4), 'a list stands for its elements';
    throws-like { (1, 2).flat((a => 1)) }, X::Multi::NoMatch, 'a pair is no number of levels';
    throws-like { Buf.new(1).flat(1) }, X::Multi::NoMatch, 'a Buf has no levels';
}

subtest 'join' => {
    is array[int].new(1, 2).join(*), '1*2', 'a native array joins with anything';
    throws-like { [1, 2].join((a => 1)) }, X::TypeCheck::Binding::Parameter, 'an Array does not';
}

subtest 'positions' => {
    my $list = (1, 2);
    throws-like { $list.BIND-POS(0, 5) }, X::Bind, 'nothing binds into a List';
    is-deeply $list, (1, 2), 'which stays as it was';
    my @a = 1, 2;
    @a.BIND-POS(0, 5);
    is-deeply @a, [5, 2], 'an Array takes it';
    nok (1, 2, 3).Seq.EXISTS-POS((1,)), 'a Seq has one position for an index that is no Int';
    ok (1, 2, 3).Seq.EXISTS-POS(()), 'the first';
    is (1, 2, 3).Seq.AT-POS(1..2), 3, 'AT-POS counts the elements';
    throws-like { (1, 2).Seq.EXISTS-POS((a => 1)) }, X::Multi::NoMatch, 'a pair is no position';
}

subtest 'isa asks for the type of a value' => {
    ok (1, 2).isa((3, 4)), 'a List';
    nok (1, 2).isa([3, 4]), 'a List is no Array';
    ok (1, 2).Seq.isa((3, 4).Seq), 'a Seq';
    nok 5.isa(class { }.new), 'an object';
    ok Map.new.isa(Map.new), 'a Map';
}

subtest 'refused arguments' => {
    throws-like { 1.25.base((1, 2)) }, X::Multi::NoMatch, 'Rat.base of a list';
    is 5.base((1, 2)), '101', 'Int.base counts one';
    throws-like { <a b>.BagHash.grab((a => 1)) }, X::Multi::NoMatch, 'BagHash.grab of a pair';
    throws-like { set(1).grab((a => 1)) }, X::Immutable, 'a Set gives nothing away';
    throws-like { "a.b".IO.extension({ 1 }) }, X::Multi::NoMatch, 'IO::Path.extension of a block';
    throws-like { Order.split((a => 1)) }, X::Multi::NoMatch, 'split of an enum type by a pair';
    throws-like { Date.new((a => 1)) }, X::Multi::NoMatch, 'Date.new of a pair';
    throws-like { IO::Path.new({ 1 }) }, X::Multi::NoMatch, 'IO::Path.new of a block';
    throws-like { Duration.new((a => 1)) }, X::Multi::NoMatch, 'Duration.new of a pair';
    throws-like { Instant.from-posix((a => 1)) }, X::Method::NotFound, 'Instant.from-posix of a pair';
    dies-ok { Whatever.new(1) }, 'Whatever.new takes nothing';
}

done-testing;
