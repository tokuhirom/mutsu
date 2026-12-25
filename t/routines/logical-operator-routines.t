use Test;

# The routines of the logical operators call a Callable operand as a thunk,
# only when the operator needs it (#23522).
plan 20;

my $ran = 0;
my &five = { $ran++; 5 };
is infix:<||>(0, &five), 5, '|| calls its right operand';
is infix:<||>(1, &five), 1, '|| that its left operand decides';
is $ran, 1, 'and does not run the right one then';
is infix:<&&>(1, &five), 5, '&& calls its right operand';
is infix:<&&>(0, &five), 0, '&& that its left operand decides';
is $ran, 2, 'and does not run the right one then';
is infix:<or>(0, { 7 }), 7, 'or';
is infix:<and>(1, { 7 }), 7, 'and';
is infix:<//>(Any, { 7 }), 7, '//';
is infix:<^^>(0, { 7 }), 7, '^^';
is infix:<||>(0, sub { 4 }), 4, 'a sub';
is infix:<||>({ 0 }, 3).^name, 'Block', 'the left one of two stays as it is';
is infix:<||>({ 0 }, { 0 }, { 9 }), 9, 'of three or more each is called';
is infix:<&&>({ 5 }, { 0 }, { 9 }), 0, 'up to the one that decides';
is infix:<//>({ Any }, { 5 }, { 9 }), 5, 'so with //';
is infix:<^^>({ 0 }, { 4 }, { 0 }), 4, 'and ^^';
ok infix:<xor>({ 0 }, { 3 }) === Nil, 'a Block on the left of xor is true';
is infix:<||>(0, * + 1).^name, 'WhateverCode', 'a WhateverCode is a value';
is infix:<//>(Any, * + 1).^name, 'WhateverCode', 'for // as well';
dies-ok { infix:<||>(0, -> $x { 3 }) }, 'a block that wants an argument dies';
