use v6;
use Test;

# A role with arguments coerces with its own COERCE.

plan 11;

role B[Str $t] { method COERCE(Str $v) { "$t:$v" but B[$t] } }

my B["h"]() $x = "a";
is $x, 'h:a', 'variable';
ok $x ~~ B["h"], 'the value does the role with that argument';
nok $x ~~ B["g"], 'and not with another';
sub f(B["h"]() $x) { $x }
is f("a"), 'h:a', 'parameter';
my class C { has B["h"]() $.x }
is C.new(x => "a").x, 'h:a', 'attribute';
is B["h"]("a"), 'h:a', 'call of the role';

role P[::T] { method COERCE(Str $v) { T.^name ~ ":$v" but P[T] } }
my P[Int]() $i = "q";
is $i, 'Int:q', 'type argument';

role N[Int $n] { method COERCE(Str $v) { "$n:$v" but N[$n] } }
my N[3]() $n = "q";
is $n, '3:q', 'number argument';

role L['hex'] { method COERCE(Str $v) { "hex:$v" but L['hex'] } }
role L['lit'] { method COERCE(Str $v) { "lit:$v" but L['lit'] } }
my L['lit']() $l = "q";
is $l, 'lit:q', 'candidate chosen by a literal';

my UInt() $u = "42";
is-deeply $u, 42, 'a subset of the core is a coercion target';
my Buf() $b .= new: 1, 2;
is-deeply $b, Buf.new(1, 2), '.= new on a coercion type calls the target';
