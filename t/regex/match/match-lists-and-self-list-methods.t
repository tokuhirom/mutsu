use Test;

# Checked against rakudo.

plan 8;

subtest 'a Match is the list of its positional captures' => {
    plan 10;
    "ab" ~~ /(.)(.)/;
    is-deeply $/».Str, ("a", "b"), 'hyper method call';
    is-deeply $/».&ord, (97, 98), 'hyper call of a routine';
    is-deeply (~<<$/), ("a", "b"), 'hyper prefix';
    is-deeply $/.deepmap(*.Str), ("a", "b"), 'deepmap';
    is-deeply $/.nodemap(*.Str), ("a", "b"), 'nodemap';
    is-deeply $/.duckmap(*.Str), ("a", "b"), 'duckmap';
    is ($/ >>~>> "x"), "abx", 'beside a hyper infix it is one value';
    "ab" ~~ /((.)(.))/;
    is-deeply $/».Str, ("ab",), 'a nested Match is one element';
    "ab" ~~ /../;
    is $/».Str.elems, 0, 'no captures, no elements';
    "ab" ~~ /$<x>=(.)/;
    is $<x>».Str.elems, 0, 'a named capture that is one Match';
}

subtest 'smartmatch against a number reads the text as one' => {
    plan 14;
    "5" ~~ /./;
    ok $/ ~~ 5, 'a Match';
    ok $/ ~~ 5e0, 'and a Num';
    nok $/ ~~ 6, 'another number';
    is (do given $/ { when 5 { "five" }; default { "no" } }), "five", 'when';
    "x" ~~ /./;
    nok $/ ~~ 0, 'a Match that is no number';
    ok "0x10" ~~ 16, 'a radix prefix';
    ok "1_0" ~~ 10, 'an underscore';
    ok "1/2" ~~ 0.5, 'a fraction';
    ok "1/3" ~~ 1/3, 'one that no Num holds';
    ok "1+2i" ~~ 1+2i, 'a Complex';
    ok "" ~~ 0, 'the empty string is 0';
    nok "abc" ~~ 0, 'any other string is not';
    ok "\x[0663]" ~~ 3, 'a digit of another script';
    nok "5x" ~~ 5, 'trailing text';
}

subtest 'Supply answers the methods of its list' => {
    plan 12;
    sub s { Supply.from-list(1, 2, 3) }
    is s.sum, 6, 'sum';
    is s.join("-"), "1-2-3", 'join';
    is-deeply s.pairs.List, (0 => 1, 1 => 2, 2 => 3), 'pairs';
    is-deeply s.kv.List, (0, 1, 1, 2, 2, 3), 'kv';
    is-deeply s.values.List, (1, 2, 3), 'values';
    is-deeply s.Set, set(1, 2, 3), 'Set';
    is-deeply s.deepmap(* + 1).List, (2, 3, 4), 'deepmap';
    is-deeply s».succ.List, (2, 3, 4), 'hyper';
    is s.batch.list».elems.join(" "), "1 1 1", 'batch without a size';
    my @seen;
    @seen.push($_) for supply { emit 1; emit 2 };
    is-deeply @seen, [1, 2], 'for over a supply';
    my $s = s;
    my $count = 0;
    $count++ for $s;
    is $count, 1, 'a variable that holds one is one item';
    is Supply.interval(0.01).head(3).sum, 3, 'a live supply is read to its end';
}

subtest 'so does Channel' => {
    plan 10;
    sub c { my $c = Channel.new; $c.send($_) for 2, 1; $c.close; $c }
    is c.sum, 3, 'sum';
    is c.join("-"), "2-1", 'join';
    is-deeply c.sort.List, (1, 2), 'sort';
    is-deeply c.reverse.List, (1, 2), 'reverse';
    is c.head, 2, 'head';
    is c.max, 2, 'max';
    is-deeply c.kv.List, (0, 2, 1, 1), 'kv';
    is-deeply c».succ.List, (3, 2), 'hyper';
    my $open = Channel.new;
    $open.send(7);
    is $open.head, 7, 'head of an open channel receives one value';
    my $closed = c;
    is-deeply $closed.fail("x"), Nil, 'fail on a closed channel does nothing';
}

subtest 'an index outside a Uni' => {
    plan 4;
    isa-ok Uni.new(65)[5], Failure, 'is a Failure';
    throws-like { Uni.new(65)[5].Str }, X::OutOfRange, message => /'0..0'/;
    is Uni.new(65)[*-1], 65, 'the last codepoint';
    throws-like { Uni.new(-1) }, X::InvalidCodepoint, message => 'Invalid surrogate codepoint -1';
}

subtest 'Str.samespace' => {
    plan 4;
    is "a  b c".samespace("x\ty\nz"), "a\tb\nc", 'takes the runs of the pattern';
    is "a b  c".samespace("x\ty"), "a\tb  c", 'a run beyond them stays';
    is "a b".samespace("xy"), "a b", 'a pattern without spaces';
    is 5.samespace(3), "5", 'a Cool';
}

subtest 'a Pair as a matcher names itself in the error' => {
    plan 2;
    throws-like { "x" ~~ (:!e) }, X::Method::NotFound,
        message => /'Or did you try to smartmatch' \s 'against' \s 'a Pair'/;
    throws-like { 5 ~~ (:nosuch) }, X::Method::NotFound, message => /"not 'nosuch'."/;
}

subtest 'error texts' => {
    plan 3;
    throws-like { Junction.new("foo", (1, 2)) }, Exception,
        message => "Junction can only have 'any', 'all', 'none', 'one' type";
    throws-like { DateTime.new(2024, 1, 1, 23, 60, 0) }, X::OutOfRange, message => /'0..59'/;
    throws-like { "a,b".split(",", :v, :k) }, X::Adverb,
        message => "Unsupported combination of adverbs ('k', 'v') passed to split on 'Str'.";
}
