use Test;

# The arguments a built-in function has a candidate for (#24441).

plan 9;

my ($five, $two) = 5, 2;
my $list = (1, 2);

subtest 'too many arguments' => {
    plan 6;
    for (:&keys, :&values, :&kv, :&pairs, :&so, :&not) -> (:key($name), :value(&routine)) {
        throws-like { routine($five, $two) }, Exception,
            message => /'expected 1 argument but got 2'/, "$name takes one argument";
    }
}

subtest 'arguments no candidate takes' => {
    plan 10;
    my $pair = (a => 1);
    my $star = *;
    throws-like { reduce($five, $two) }, X::Multi::NoMatch, 'reduce';
    throws-like { map($five) }, X::Multi::NoMatch, 'map';
    throws-like { uniprop($five, $two) }, X::Multi::NoMatch, 'uniprop';
    throws-like { exp($five, "b") }, X::Multi::NoMatch, 'exp';
    throws-like { samecase("a", $star) }, X::Multi::NoMatch, 'samecase';
    throws-like { trim($pair) }, X::Multi::NoMatch, 'trim';
    throws-like { rotate($five) }, X::Multi::NoMatch, 'rotate';
    throws-like { split($star, $five) }, X::Multi::NoMatch, 'split';
    throws-like { classify($five, 1, 2) }, X::Multi::NoMatch, 'classify';
    throws-like { categorize($five, 1, 2) }, X::Multi::NoMatch, 'categorize';
}

subtest 'a value that is no Cool has no text routine' => {
    plan 6;
    my $pair = (a => 1);
    my $star = *;
    for (:&uc, :&chars, :&flip) -> (:key($name), :value(&routine)) {
        throws-like { routine($pair) }, X::Method::NotFound, "$name of a Pair";
        throws-like { routine($star) }, X::Method::NotFound, "$name of a Whatever";
    }
}

subtest 'a string that is no number' => {
    plan 5;
    throws-like { log($five, "b") }, X::Str::Numeric, 'log';
    throws-like { atan2($five, "b") }, X::Str::Numeric, 'atan2';
    throws-like { is-prime("b") }, X::Str::Numeric, 'is-prime';
    throws-like { round($five, "b") }, X::Str::Numeric, 'round';
    is log("8", "2"), 3, 'a string that is one';
}

subtest 'a list given for a number' => {
    plan 5;
    is round($five, $list), 6, 'round';
    is chop("abc", $list), "a", 'chop';
    is-deeply is-prime((3, 1, 2)), True, 'is-prime';
    is-deeply floor(True), True, 'floor of a Bool';
    is-deeply round(<1+2i>), <1+2i>, 'round of a Complex';
}

subtest 'combinations and permutations of a number' => {
    plan 5;
    is-deeply combinations(2.5).List, ((), (0,), (1,), (0, 1)), 'combinations of a Rat';
    is-deeply combinations(-2).List, ((),), 'combinations of a negative number';
    is-deeply permutations(2.5).List, ((0, 1), (1, 0)), 'permutations of a Rat';
    is-deeply permutations((1..2)).List, ((1, 2), (2, 1)), 'permutations of a Range';
    is-deeply permutations(True).List, ((0,),), 'permutations of a Bool';
}

subtest 'only the argument before the list' => {
    plan 5;
    is-deeply head($five).List, (), 'head';
    is-deeply tail($five).List, (), 'tail';
    is-deeply grep($five).List, (), 'grep';
    is gist($five, $two), '(5 2)', 'gist of several values';
    is gist((1..4)), '1..4', 'gist of one value';
}

subtest 'an argument without a number' => {
    plan 4;
    my $pair = (a => 1);
    throws-like { round($five, $pair) }, X::Coerce::Impossible, 'the scale of round';
    throws-like { 1.5.round({;}) }, X::Coerce::Impossible, 'and of the method';
    my class Four is Real { method Bridge { 4e0 } }
    ok Four.new ~~ Numeric, 'an object of a class that is Real is Numeric';
    my class Real { }
    nok Real.new ~~ Numeric, 'one of a class of that name is not';
}

subtest 'undefined values and type objects' => {
    plan 4;
    is-deeply (quietly (Str, -2).map(&abs).List), (0, 2), 'map with a numeric routine';
    is-deeply (quietly (Str, "a").map(&uc).List), ("", "A"), 'map with a text routine';
    throws-like { push(Int, 2) }, X::Assignment::RO, 'push to a type object';
    is-deeply duckmap({ $_ + 1 }, 2), (3,), 'duckmap of one value';
}
