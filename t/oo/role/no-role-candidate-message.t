use v6;
use Test;

# A role application no candidate takes reports the call and the candidates
# (#24671).

plan 13;

role Q[Int $x] { }
role Q[Str $x] { }
role Where[Int $n where * > 2] { }
role Named[$x, :$k!] { }
role None { }
role Many[::T, @a, %h, &c, $d = 3, *@r] { }

sub message-of($code) {
    use MONKEY-SEE-NO-EVAL;
    try EVAL $code;
    $!.message
}
sub is-refused($code, $role, $call, @signatures, $what) {
    is message-of($code),
        "No appropriate parametric role variant available for '$role':\n"
        ~ "    Cannot resolve caller ($call); none of these signatures matches:"
        ~ @signatures.map({ "\n        (::\$?CLASS ::::?CLASS Mu$_)" }).join,
        $what;
}

my @q = ', Int $x)', ', Str $x)';
@q .= map(*.chop);

is-refused 'class A1 does Q[1.5] { }', 'Q', 'A1, Rat:D', @q, 'a class';
is-refused 'class A2 does Q { }', 'Q', 'A2', @q, 'no arguments';
is-refused 'class A3 does Q[1, 2] { }', 'Q', 'A3, Int:D, Int:D', @q, 'too many arguments';
is-refused 'class A4 { also does Q[1.5] }', 'Q', 'A4, Rat:D', @q, '`also does`';
is-refused 'Q[1.5].new', 'Q', 'Q[Rat], Rat:D', @q, 'the role in an expression';
is-refused 'class P1::C does Q[1.5] { }', 'Q', 'P1::C, Rat:D', @q, 'a class in a package';
is-refused 'class A5 does Where[1] { }', 'Where', 'A5, 1',
    [', Int $n where { ... }'], 'a condition shows the value';
is-refused 'class A6 does Named[1] { }', 'Named', 'A6, Int:D',
    [', Mu $x, Mu :$k!'], 'a required named parameter';
is-refused 'class A7 does None[1, "a", Int, (1,2), [1]] { }', 'None',
    'A7, Int:D, Str:D, Int:U, List:D, Array:D', [''], 'a role without parameters';
is-refused 'None[1].new', 'None', 'None[Int], Int:D', [''], 'the same in an expression';
is-refused 'class A8 does Many[1] { }', 'Many', 'A8, Int:D',
    [', ::T Mu, @a, %h, &c, Mu $d = 3, *@r'], 'every kind of parameter';

use MONKEY-SEE-NO-EVAL;
try EVAL 'class A9 does Q[1.5] { }';
isa-ok $!, X::Role::Parametric::NoSuchCandidate, 'the exception';
lives-ok { EVAL 'class A10 does Q["a"] { }' }, 'a matching candidate is composed';
