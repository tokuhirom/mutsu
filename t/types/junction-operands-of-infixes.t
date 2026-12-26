use Test;

# An infix with a Junction operand runs once for each eigenstate (#24296).

my \J = 1 | 2;

my @cases =
    'x',      { "a" x J },          'any("a", "aa")',
    'x left', { J x 3 },            'any("111", "222")',
    'xx',     { (3 xx J).gist },    '"any((3), (3 3))"',
    'gcd',    { (4 | 6) gcd 8 },    'any(4, 2)',
    'lcm',    { J lcm 3 },          'any(3, 6)',
    '+&',     { J +& 3 },           'any(1, 2)',
    '+|',     { 4 +| J },           'any(5, 6)',
    '+^',     { J +^ 3 },           'any(2, 1)',
    '+<',     { 3 +< J },           'any(6, 12)',
    '+>',     { 3 +> J },           'any(1, 0)',
    '~&',     { ("a" | "b") ~& "a" }, 'any("a", "`")',
    '~|',     { J ~| 3 },           'any("3", "3")',
    'cmp',    { ("a" | "b") cmp "a" }, 'any(Order::Same, Order::More)',
    'coll',   { ("a" | "b") coll "a" }, 'any(Order::Same, Order::More)',
    'unicmp', { ("a" | "b") unicmp "a" }, 'any(Order::Same, Order::More)',
    'before', { J before 2 },       'any(Bool::True, Bool::False)',
    'after',  { 2 after J },        'any(Bool::True, Bool::False)',
    '=~=',    { J =~= 2 },          'any(Bool::False, Bool::True)',
    '..',     { J .. 3 },           'any(1..3, 2..3)',
    '..^',    { 0 ..^ J },          'any(^1, ^2)',
    '^..',    { J ^.. 3 },          'any(1^..3, 2^..3)',
    '^..^',   { J ^..^ 3 },         'any(1^..^3, 2^..^3)',
    'prefix ^', { ^J },             'any(^1, ^2)',
    '(==)',   { ("a" | "b") (==) "a" }, 'any(Bool::True, Bool::False)',
    ;

plan @cases / 3 + 12;

for @cases -> $name, &code, $expected {
    # `.raku` of the Range from 0 differs in spelling only.
    is code().raku.subst('0..^', '^', :g), $expected, $name;
}

is-deeply J !%% 3, True, '!%% negates the Junction';
is-deeply 3 !%% J, False, '!%% with True for one eigenstate';

my $a = "a";
$a x= J;
is $a.raku, 'any("a", "aa")', 'x=';
my $n = 5;
$n +|= 2 | 8;
is $n.raku, 'any(7, 13)', '+|=';
my $count = J;
is ("a" x $count).raku, 'any("a", "aa")', 'a Junction in a variable';
is ((1 & 2) gcd (2 | 4)).raku, 'all(any(1, 1), any(2, 2))', 'two Junctions';
is ((2 | 4) gcd (1 & 2)).raku, 'all(any(1, 1), any(2, 2))', 'all goes first';

is ((1 & 5) max 3).raku, 'all(1, 5)', 'max keeps all';
is ((1 | 5) max 3).raku, '3', 'max and any';
is (3 min (1 | 5)).raku, 'any(1, 5)', 'min and any';

ok 3 ~~ 1 .. (2 | 5), 'a smartmatch against a Range of a Junction';

class Whole { }
multi infix:<gcd>(Junction $j, Whole $) { "whole" }
is J gcd Whole.new, 'whole', 'a candidate that takes the Junction gets it';
