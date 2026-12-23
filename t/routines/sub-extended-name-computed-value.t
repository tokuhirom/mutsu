use Test;

# The parenthesized value of an extended routine name is computed at compile
# time, in an EVAL as in a program (#23084).

plan 8;

is EVAL('sub a:x(1+2) { 5 }; a:x<3>()'), 5, 'arithmetic';
is EVAL('sub a:x(2 * (3 - 7)) { 5 }; a:x<-8>()'), 5, 'nested arithmetic';
is EVAL('constant n = 3; sub a:x(n) { 5 }; a:x<3>()'), 5, 'an integer constant';
is EVAL('constant n = 3; sub a:x(n*2-1) { 5 }; a:x<5>()'), 5, 'arithmetic over one';
is EVAL('constant $n = 3; sub a:x($n) { 5 }; a:x<3>()'), 5, 'a constant with a sigil';
is EVAL('constant $n = "q"; sub a:x($n) { 5 }; a:x<q>()'), 5, 'a string one';
constant $k = 4;
sub b:y($k) { 6 }
is b:y<4>(), 6, 'the same outside an EVAL';
is b:y(4), 6, 'and called with a parenthesized value';
