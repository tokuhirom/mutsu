use Test;

# `$LEXICAL::x`, `$MY::x` and the like as an argument name the variable
# itself, whatever kind of call takes them (#24825).

plan 11;

my $x = 1;
sub named-too($a is rw, :$k) { $a++ }
named-too($LEXICAL::x, :k);
is $x, 2, '$LEXICAL::x beside a named argument';
named-too($MY::x, :k);
is $x, 3, '$MY::x';
named-too($UNIT::x, :k);
is $x, 4, '$UNIT::x';

sub with-state($a is rw) { state $z; $a++ }
with-state($LEXICAL::x);
is $x, 5, 'a callee with a state variable';

class C { method inc($a is rw) { $a++ } }
C.inc($LEXICAL::x);
is $x, 6, 'a method';
C.inc($MY::x);
is $x, 7, 'a method, $MY::x';

my &f = -> $a is rw { $a++ };
f($LEXICAL::x);
is $x, 8, 'a pointy block';
&f($MY::x);
is $x, 9, 'a pointy block, called by its variable';

{
    my $x = 20;
    with-state($LEXICAL::x);
    is $x, 21, 'the innermost variable';
    with-state($OUTER::x);
    is $x, 21, '$OUTER::x is not that one';
}
is $x, 10, 'but the one outside';
