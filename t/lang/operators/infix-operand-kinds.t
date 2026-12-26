use Test;

# Operands of a kind an infix operator meets rarely, compared with rakudo.

plan 13;

subtest 'a QuantHash smartmatches a Pair by its key' => {
    ok  <a a b>.Bag ~~ (a => 2), 'the weight matches';
    nok <a a b>.Bag ~~ (a => 1), 'another weight';
    ok  <a a b>.Bag ~~ (a => * > 1), 'the value is a matcher';
    ok  <a b>.Set ~~ (a => True), 'a member of a Set';
    ok  <a>.SetHash ~~ :a, 'a colonpair';
    nok <a>.Set ~~ :!z, 'a key that is missing';
    ok  (a => 1.5).Mix ~~ (a => 1.5), 'a Mix';
}

subtest 'a Pair matches a regex by its key' => {
    nok (a => 1) ~~ /1/, 'not by the value';
    ok  (abc => 'x') ~~ /b(.)/, 'by the key';
    is $0, 'c', 'the capture is set';
}

subtest 'a big Int divided by zero' => {
    my $r = 10**30 / 0;
    isa-ok $r, Rational, 'is a Rational with a zero denominator';
    is $r.Num, Inf, 'whose Num is Inf';
    throws-like { $r.Str }, X::Numeric::DivideByZero, 'and dies when it is read';
}

subtest 'junctions under a metaoperator hold what the operator answers' => {
    my @r = ((1|2),) Z+ (1,);
    is @r[0].gist, 'any(2, 3)', 'values';
    throws-like { say ((1|2),) Z+ ('abc',) }, X::Str::Numeric,
        'an operand that is no number is not passed over';
}

subtest 'the count of x' => {
    is 5 x slip(1, 2), '55', 'a Slip counts its elements';
}

subtest 'string-bitwise operators take the Str of their operands' => {
    my class P { method Str { 'P' } }
    is P.new ~| 'a', 'q', 'an object with its own Str';
    is &infix:<~|>(P.new, 'a'), 'q', 'the called form';
    is-deeply ((P.new,) Z~| ('a',)).List, ('q',), 'under Z';
    is ([~|] P.new, 'a'), 'q', 'in a reduction';
}

subtest 'a type object is empty for a string-bitwise operator' => {
    my $warned = 0;
    CONTROL { when CX::Warn { $warned++; .resume } }
    is 'abc' ~| Str, 'abc', '~|';
    is 'abc' ~& Str, '', '~&';
    is 'abc' ~^ Any, 'abc', '~^';
    is $warned, 3, 'and each warns';
}

subtest 'a regex is its name in a string metaoperator' => {
    my $warned = 0;
    CONTROL { when CX::Warn { $warned++; .resume } }
    is-deeply ((/a/,) X~ 1).List, ('1',), 'X~ over a regex without a name';
    is ([~] /a/, 'b'), 'b', '[~]';
    is $warned, 2, 'and warns';
}

is (0 ..^ 10**30).raku, '^1000000000000000000000000000000', 'a range up to a big Int';

is (any((1, 2), [3, 4], 5),).gist, '(any((1 2), [3 4], 5))',
    'the gist of a junction in a list keeps the brackets of its eigenstates';
is {a => any(Nil, Any)}.gist, '{a => any(Nil, (Any))}', 'in a hash as well';

class G { method gist { 'GG' } }
is ((G.new|1), 2).gist, '(any(GG, 1) 2)', 'an object in a junction in a list has its own gist';
throws-like { sub f { fail 'boom' }; (any(f(), 1),).gist }, X::AdHoc,
    'a Failure in a junction in a list is not passed over', message => 'boom';
