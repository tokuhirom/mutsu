use Test;

# A call in an `EVAL`'d string names the nearest routine of its name around the
# `EVAL`: a `&f` variable or parameter too, over a `multi` farther out (#24149).

plan 18;

multi f($x) { 'multi' }
proto p(Int $x) {*}
multi p($x) { 'multi' }
sub s($x) { 'sub' }

{
    my &f = -> $x { 'var' };
    is EVAL(q[f(3)]), 'var', 'a `&f` variable over a multi';
    is EVAL(q[f 3]), 'var', '... in a listop call';
    is EVAL(q[&f(3)]), 'var', '... through the sigil';
    is EVAL(q[EVAL 'f(3)']), 'var', '... in an EVAL of an EVAL';
    is EVAL(q[my @a = 1, 2; @a.map({ f($_) }).join(' ')]), 'var var', '... in a closure of the string';
    is EVAL(q[class B1 { method m { f(3) } }; B1.m]), 'var', '... in a method of the string';
}
is f(3), 'multi', 'the multi is back after the block';

{
    my &p = -> $x { 'var' };
    is EVAL(q[p(3)]), 'var', 'a variable over a multi with a proto';
}

{
    my &s = -> $x { 'var' };
    is EVAL(q[s(3)]), 'var', 'a variable over a sub';
}

{
    my &abs = -> $x { 'var' };
    is EVAL(q[abs(3)]), 'var', 'a variable over a built-in';
    my &ok = -> $x { 'var' };
    is EVAL(q[ok(3)]), 'var', 'a variable over an imported multi';
}

sub param(&f) { EVAL q[f(3)] }
is param(-> $x { 'param' }), 'param', 'a parameter';
sub nested(&f) { EVAL q[sub h { f(3) }; h()] }
is nested(-> $x { 'param' }), 'param', '... in a sub of the string';
class A { method m(&f) { EVAL q[f(3)] } }
is A.m(-> $x { 'param' }), 'param', '... of a method';

{
    my sub p($x) { 'block' }
    is EVAL(q[p(3)]), 'block', "a block's sub over a multi with a proto";
    is EVAL(q[&p.signature.raku]), ':($x)', '... and its signature';
    is &p.signature.raku, ':($x)', '... outside EVAL too';
    my &f = { 'var' };
    is EVAL(q[sub f { 'inner' }; f()]), 'inner', "the string's own sub is nearer still";
}
