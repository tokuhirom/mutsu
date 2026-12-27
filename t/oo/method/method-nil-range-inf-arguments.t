use v6;
use Test;

# Core methods given `Nil`, a range or an endless number (#25141).

plan 9;

sub dies-with(&code, $message, $name) {
    my $got;
    { code(); CATCH { default { $got = .message } } }
    is $got, $message, $name;
}

subtest 'a count with no Int' => {
    plan 8;
    dies-with { 8.roots(Inf).elems }, 'Cannot convert Inf to Int', 'roots(Inf)';
    dies-with { 8.roots(NaN).elems }, 'Cannot convert NaN to Int', 'roots(NaN)';
    dies-with { 5.base(Inf).chars }, 'Cannot convert Inf to Int', 'base(Inf)';
    dies-with { (1, 2).tree(Inf).elems }, 'Cannot convert Inf to Int', 'tree(Inf) of a list';
    is 5.tree(Inf), 5, 'tree(Inf) of a value that is no list';
    dies-with { (1, 2).AT-POS(Inf).Str }, 'Cannot index List with Inf', 'List.AT-POS(Inf)';
    dies-with { (1, 2).Seq.AT-POS(NaN).Str }, 'Cannot index Seq with NaN', 'Seq.AT-POS(NaN)';
    dies-with { [1, 2].EXISTS-POS(Inf).Str }, 'Cannot index Array with Inf', 'Array.EXISTS-POS(Inf)';
}

subtest 'AT-POS(Inf) answers a Failure' => {
    plan 3;
    my $failure = (1, 2).AT-POS(Inf);
    isa-ok $failure, Failure, 'the answer';
    isa-ok $failure.exception, X::Item, 'its exception';
    is $failure.exception.index, Inf, 'its index';
    $failure.so;
}

subtest 'a pair against a range is ordered by its text' => {
    plan 7;
    nok (a => 1) ~~ 0..1, 'after the numbers';
    ok (3 => 1) ~~ 0..5, 'between two numbers';
    ok (a => 1) ~~ -Inf..Inf, 'an endless range';
    nok (a => 1) ~~ *..5, 'after the end';
    ok (a => 1) ~~ 5..*, 'after the start';
    ok (1 => 2) ~~ (1 => 1)..(1 => 3), 'between two pairs';
    is {a => 1, b => 2}.grep(0..1).elems, 0, 'grep with a range';
}

subtest 'rotor and tree with a range' => {
    plan 5;
    is-deeply (1..3).rotor(0..1), ((), (1,), (), (2,), (), (3,), ()).Seq,
        'the counts of a range are used round by round';
    is-deeply (1..6).rotor(1..2), ((1,), (2, 3), (4,), (5, 6)).Seq, 'from 1';
    is (1, (2, (3, 4))).tree(1..2).raku, (1, (2, (3, 4))).tree(2).raku, 'a range of two is 2';
    is (1, (2, (3, 4))).tree([1, 2]).raku, (1, (2, (3, 4))).tree(2).raku, 'and so is a list';
    is (1, (2, 3)).tree([*.join("-"), *.join("+")]), '1-2+3', 'a list of closures is no count';
}

subtest 'polymod by zero dies when that digit is read' => {
    plan 5;
    my $digits = 7.polymod(3, 0, 2);
    isa-ok $digits, Seq, 'the answer';
    is $digits[0], 1, 'the first digit';
    dies-with { $digits[1].Str }, 'Attempt to divide 2 by zero using polymod', 'the second';
    is 7e0.polymod(2, 0)[0], 1, 'of a Num';
    dies-with { my @all = 7.polymod(0) }, 'Attempt to divide 7 by zero using polymod', 'all of them';
}

subtest 'splice of a native array reads any count' => {
    plan 5;
    my int @a = 1, 2, 3;
    is-deeply @a.splice(0..1).List, (3,), 'a range';
    is-deeply @a.List, (1, 2), 'what is left';
    is-deeply @a.splice(0, Nil).List, (1, 2), 'Nil as the size';
    my int @b = 1, 2, 3;
    is-deeply @b.splice(1.5).List, (2, 3), 'a Rat';
    my @plain = 1, 2, 3;
    throws-like { @plain.splice(0..1) }, X::Multi::NoMatch, 'an Array takes an Int';
}

subtest 'Nil' => {
    plan 8;
    is-deeply Array[Int].new(1, Nil)[1], Int, 'an element of Array[Int].new';
    is Buf.new(65).decode(Nil), 'A', 'decode';
    quietly is bag('a').pickpairs(Nil).elems, 0, 'pickpairs';
    quietly is Any.head(Nil).elems, 0, 'Any.head';
    dies-ok { my $r = Buf.new(1).append(Nil); }, 'Buf.append';
    dies-ok { my $r = Buf.new(1).push(1, "x"); }, 'Buf.push of several';
    lives-ok { my $r = Buf.new(1).push("x"); $r.so }, 'Buf.push of one fails softly';
    throws-like { "a/b.txt".IO.extension(Nil) }, X::Multi::NoMatch, 'IO::Path.extension';
}

subtest 'arguments no candidate takes' => {
    plan 3;
    throws-like { \(1, 2).flat(1) }, X::Multi::NoMatch, 'Capture.flat';
    throws-like { Less.samespace(Nil) }, X::Multi::NoMatch, 'samespace(Nil)';
    dies-with { Date.new(2024, 2, 29).later(0..1) },
        'This type (Int) does not support positional operations', 'Date.later of a range';
}

subtest 'other answers' => {
    plan 5;
    ok "abcd" ~~ /b(c)/, 'a match';
    is $/.slice(0), 'c', 'slice reads the captures of a match';
    dies-with { (-2).exp(Inf).Str }, 'Numeric underflow', 'Inf ** -2';
    dies-with { (Inf ** -0.5).Str }, 'Numeric underflow', 'Inf ** -0.5';
    is 2 ** -Inf, 0, '2 ** -Inf';
}
