use Test;

# Blocks with a `&f` parameter, called from .map, .grep, loops and by hand.

plan 27;

my @a = 1, 2;
my @b = (^3).map(-> $j { -> *@x { "$j:@x[]" } });

is @b.map(-> &b { b(|@a) }).join('|'), '0:1 2|1:1 2|2:1 2', 'called with a slip';
is @b.kv.map(-> $i, &b { "$i=" ~ b(7) }).join('|'), '0=0:7|1=1:7|2=2:7',
    'beside a scalar parameter, over .kv';
is @b.map(-> &b { b 5 }).join('|'), '0:5|1:5|2:5', 'called without parentheses';
is @b.map(-> &b { &b(5) }).join('|'), '0:5|1:5|2:5', 'called with its sigil';
is @b.map(-> &b { &b })[1].(9), '1:9', 'the parameter itself';
is @b.map(-> &b { &b.arity }).join('|'), '0|0|0', 'a method call on it';
is @b.grep(-> &b { b(1).starts-with('1') }).elems, 1, '.grep';
is @b.map(-> &b { my $r = b(1); $r ~ '!' }).join('|'), '0:1!|1:1!|2:1!', 'beside a declaration';
is @b.map(-> &b { (1, 2).map({ b($_) }).join('+') }).join('|'), '0:1+0:2|1:1+1:2|2:1+2:2',
    'captured by an inner block';

# The argument has to be a code value.
throws-like { @a.map(-> &b { 1 }).join }, X::TypeCheck::Binding::Parameter, '.map over numbers';
throws-like { @a.grep(-> &b { 1 }).elems }, X::TypeCheck::Binding::Parameter, '.grep over numbers';
throws-like { @a.kv.map(-> $i, &b { 1 }).join }, X::TypeCheck::Binding::Parameter,
    '.map with two parameters over numbers';
my &two = -> &c, $x { c($x) };
throws-like { two(3, 1) }, X::TypeCheck::Binding::Parameter, 'a call by hand';
is two({ $_ * 2 }, 21), 42, 'a block';
is two(* + 1, 1), 2, 'a WhateverCode';
is two(&uc, 'ab'), 'AB', 'a built-in';
dies-ok { (-> &c { &c = { 3 }; c() })({ 4 }) }, 'the parameter is read-only';

class Callee does Callable { method CALL-ME(*@a) { "C@a[]" } }
is (Callee.new,).map(-> &b { b(4) }).join, 'C4', 'an object with CALL-ME';
multi either(Int $x) { 'I' }
multi either(Str $x) { 'S' }
is (-> &b { b(1) ~ b('x') })(&either), 'IS', 'a multi';
sub fact(&s, $n) { $n ?? $n * s(&s, $n - 1) !! 1 }
is (-> &b { b(&b, 5) })(&fact), 120, 'handed to itself';

# The name reaches neither the routine of that name nor a callee.
sub b(*@z) { "outer @z[]" }
sub callee { b(3) }
is @b.map(-> &b { b(1) }).join('|'), '0:1|1:1|2:1', 'the parameter hides a sub';
is @b.map(-> &b { callee() }).join('|'), 'outer 3|outer 3|outer 3', 'a callee sees the sub';
is (-> &b { b(1) ~ do { my &b = { "inner$_" }; b(2) } })({ "o$_" }), 'o1inner2',
    'an inner declaration of the name';
is (-> &b { EVAL 'b(2)' })({ "ev$_" }), 'ev2', 'read by an EVAL';

my &held = { "one$_" };
is (-> &held { held(1) })({ "two$_" }), 'two1', 'a captured variable of that name';
is held(1), 'one1', 'which keeps its value';
my $block = { "sv$_" };
is (-> &b { b(1) })($block), 'sv1', 'the value of a scalar';
