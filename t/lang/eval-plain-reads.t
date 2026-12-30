# An EVAL that declares nothing skips the steps that exist for declarations;
# what it reads, and what it may not, stays as for any other EVAL.
use Test;
use MONKEY-SEE-NO-EVAL;

plan 24;

my $x = 5; my @a = 1, -2, 3; my %h = a => 1, b => [4, 5];
my \term = 7;
sub idn($n) { $n }
sub typed(Int $n) { $n * 2 }

is EVAL('$x + 1'), 6, 'a scalar';
is EVAL('@a[1].abs + %h<b>[1]'), 7, 'elements and a method';
is EVAL('[1, 2, $x].sum'), 8, 'an array composer';
is EVAL('"$x-@a[]-%h<a>"'), '5-1 -2 3-1', 'an interpolated string';
is EVAL('idn($x) + typed(3)'), 11, 'routine calls';
is EVAL('idn(1); @a.elems'), 3, 'two statements';
is EVAL('@a.push(9); @a.pop'), 9, 'a mutating method';
is @a.elems, 3, '... on the variable itself';

{
    my $x = 'inner';
    is EVAL('$x ~ 1'), 'inner1', 'an inner variable of the same name';
}
is EVAL('$x'), 5, '... and the outer again';

class C {
    has $.q = 4;
    method accessor { EVAL('$.q + $x') }
}
is C.new.accessor, 9, 'an accessor call, in a method';

throws-like '$nope + 1', X::Undeclared, 'an undeclared scalar';
throws-like '@a[0] + @nope[0]', X::Undeclared, 'an undeclared array';
throws-like 'nope($x)', X::Undeclared::Symbols, 'an undeclared routine';
throws-like '$^a + 1', X::Placeholder::Mainline, 'a placeholder';
throws-like '@_.elems', X::Placeholder::Mainline, 'the implicit one';
throws-like '$!p + 1', X::Syntax::NoSelf, 'an attribute outside a class';
throws-like 'typed("a")', X::TypeCheck::Argument, 'an argument of the wrong type';
throws-like '$x.nope', X::Method::NotFound, 'a missing method';

{
    my $seen = 0;
    for ^3 { my $k = $_; $seen += EVAL('$k + $x') }
    is $seen, 18, 'a loop variable, each time round';
    my @made = (^3).map({ my $k = $_; EVAL('$k * 2') });
    is-deeply @made, [0, 2, 4], '... and in a block';
}
is EVAL('$_ + 1') , 4, 'the topic' given 3;
is EVAL('EVAL(q[my $z = 2; $z]) + $x'), 7, 'an EVAL in one';
dies-ok { EVAL('$z') }, '... leaks no variable';
