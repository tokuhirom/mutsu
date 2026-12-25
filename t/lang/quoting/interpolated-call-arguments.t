use Test;

# A call inside a string takes the argument list a call outside one takes.
plan 22;

my $f = -> *@a, :$n { "<@a[]|{$n // '-'}>" };
is "$f([1, 2])", '<1 2|->', 'an array argument';
is "$f(1, (2, 3))", '<1 2 3|->', 'a list argument';
is "$f('a,b', 2)", '<a,b 2|->', 'a comma in a quoted argument';
is "$f(|(1, 2))", '<1 2|->', 'a slip';
is "$f(1, 2,)", '<1 2|->', 'a trailing comma';
is "$f(")")", '<)|->', 'a quoted parenthesis';
is "$f(:n(3), 1) $f(1, n => 4)", '<1|3> <1|4>', 'named arguments';
is "$f( )", '<|->', 'no arguments';

sub g(*@a, :$n) { $f(|@a, :$n) }
is "&g(1, [2, 3], :n(4))", '<1 2 3|4>', 'a sub call';
is "&g(")", 1)", '<) 1|->', 'with a quoted parenthesis';

class A {
    method m(*@a, :$n) { $f(|@a, :$n) }
    method t { "$.m(1, [2, 3], :n(4)) $.m(")")" }
}
is A.t, '<1 2 3|4> <)|->', 'a call on self';
my $o = A.new;
is "$o.m([1, 2], 3).chars()", '9', 'a method chain';
is "$o.m(")").subst("(", ")")", '<)|->', 'with quoted parentheses';

my $s = 'abc';
is "$s.substr(1;2)", $s.substr(1;2), 'an argument list with a semicolon';
is "$s.comb(/<[ab]>/).elems()", '2', 'a regex argument';
is "$s.&g(1)", '<abc 1|->', 'a sub called as a method';

my %h = c => { 5 };
my @c = { 6 },;
is "%h<c>() @c[0]()", '5 6', 'a call of an element';

for '"$s.substr(1 2)"', '"$s(1 2)"', '"&g(1 2)"', '"$s.substr("', '"$s[0"' -> $code {
    dies-ok { EVAL $code }, "$code does not compile";
}
