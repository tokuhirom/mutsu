use Test;

# Two routines of one name in one scope are refused, whatever their bodies.

plan 13;

for 'sub f {1}; sub f {1}',
    'sub f {}; sub f {2}',
    'sub f($x) {1}; sub f($x) {1}',
    'class A { sub f {1}; sub f {1} }',
    '{ my sub f {1}; my sub f {1} }' -> $code {
    throws-like { EVAL $code }, X::Redeclaration, $code;
}

lives-ok { EVAL 'sub f {...}; sub f {1}' }, 'a stub may be completed';
is EVAL('sub f {1}; { sub f {2} }; f'), 1, 'an inner block has its own';
is EVAL('multi f(Int) {1}; multi f(Str) {2}; f("a")'), 2, 'multis are a family';
is EVAL('anon sub f {1}; anon sub f {2}; 3'), 3, 'an anon sub declares nothing';
is EVAL('BEGIN { sub f {1} }; sub f {2}; f'), 2, 'a BEGIN block has its own';
is EVAL('sub f {1}; EVAL "sub f \{2}; f"'), 2, 'an EVAL is a scope of its own';
is EVAL('if 1 { sub f {1} } else { sub f {2} }; 4'), 4, 'so are the branches of an if';
is EVAL('sub f {1}; class B { sub f {2}; method m { f } }; B.m ~ f'), '21', 'and a class body';
