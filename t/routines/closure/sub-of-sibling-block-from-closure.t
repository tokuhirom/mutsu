use Test;

# A closure calls the sub its own block declares, also when a sibling block
# declares one of the same name and a string mentions a call of it (#24332).

plan 8;

sub run(&c) { c() }

{ sub f($p) { 5 }; is run({ f(3) }), 5, 'the first block, without a string' }
{ sub f($p) { 6 }; is run({ f(3) }), 6, "f(3) in the second block" }
{ sub f($p) { 7 }; is run({ f(3) }), 7, 'the third block, without a string' }

sub g($p) { 1 }
{ sub g($p) { 2 }; is run({ g(3) }), 2, 'an inner sub beside an outer one' }
{ sub g($p) { 3 }; is run({ g(3) }), 3, "g(3) with an inner sub beside an outer one" }
is run({ g(3) }), 1, "g(3) after the blocks is the outer sub";

{
    sub h($p) { 6 }
    my &c = { h(3) };
    { sub h($p) { 7 }; is c(), 6, "h(3) in a closure made before the inner block" }
    is c(), 6, 'and after it';
}
