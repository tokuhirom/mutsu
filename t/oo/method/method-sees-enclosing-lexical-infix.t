use Test;

# #22172: a method body sees an operator the enclosing scope declares as a
# lexical, as a sub body does.

plan 3;

my &infix:<+> := -> $a, $b { "custom" };
class K {
    method m { 1 + 2 }
    method n { my $x = 5; $x + 1 }
}
is K.m, 'custom', 'a method uses the enclosing lexical infix';
is K.n, 'custom', 'also with a variable operand';
sub s { 1 + 2 }
is s(), 'custom', 'a sub does too';

