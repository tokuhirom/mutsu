use Test;

# A block's `my` variable is the block's from its start: a nested block written
# ahead of the declaration means that variable, not an outer one of the same
# name (#24380).

plan 35;

my $x = 1;
my @a = 1;
my %h = a => 1;
my \t = 1;
constant c = 1;

{ my $f = { $x }; my $x = 6; is $f(), 6, 'a closure ahead of the declaration' }
{ my $f = { $x }; nok $f().defined, 'before the declaration runs it is undefined'; my $x = 6; is $f(), 6, '... and then set' }
{ sub f { $x }; my $x = 6; is f(), 6, 'a sub' }
{ my $f = { "a$x" }; my $x = 6; is $f(), 'a6', 'in a string' }
{ my $f = { my $y = $x; $y }; my $x = 6; is $f(), 6, 'in an initializer' }
{ my $f = { $x = 9 }; $f(); my $x; is $x, 9, 'a declaration without a value keeps what is there' }
is $x, 1, 'the outer variable is as it was';
{ my $f = { @a.push: 2 }; my @a = 5, 6; $f(); is @a, [5, 6, 2], 'an array' }
is @a, [1], '... not the outer one';
{ my $f = { %h<b> = 3 }; my %h = c => 1; $f(); is %h.keys.sort, <b c>, 'a hash' }
{ my $f = { $x }; my Int $x = 6; is $f(), 6, 'a typed variable'; dies-ok { $x = 'a' }, '... keeps its type' }
{ my $f = { $x }; my $x := 6; is $f(), 6, 'a binding' }
{ my $f = { @a[0] }; my @a := <p q>; is $f(), 'p', 'an array binding' }
{ my $f = { $x }; my ($x, $y) = 6, 7; is $f(), 6, 'one of a list'; is $y, 7, '... and the other' }
{ my $f = { $x }; my $x is default(4); is $f(), 4, 'is default' }
{ my $f = { $x }; my $x += 5; is $f(), 5, 'my $x += 5' }
{ my $f = { EVAL q[$x] }; my $x = 6; is $f(), 6, 'an EVAL' }

{
    my @f;
    for 1..3 { @f.push: sub { $x++ }; my $x = $_ * 10 }
    is @f.map({ $_() }).list, (10, 20, 30), 'each iteration has its own';
    is @f.map({ $_() }).list, (11, 21, 31), '... which keeps its value';
}

{ my $f = -> $x { $x }; my $x = 6; is $f(2), 2, 'a parameter of the closure is nearer' }
{ my $f = { my $x = 3; $x }; my $x = 6; is $f(), 3, 'and so is its own variable' }
sub p($x) { my $f = { $x }; $f() }
is p(4), 4, 'a parameter';

{ my $f = { t }; my \t = 5; is $f(), 5, 'a sigilless variable' }
{ my $f = { t }; my $y = 7; my \t = $y; t = 8; is $f() ~ $y, '88', '... bound to a variable' }
{ my $f = { t }; my \t = 5; dies-ok { t = 3 }, '... or to a value, which is immutable' }
{ my $r = t if my \t = 5; is $r, 5, 'declared by a statement modifier' }
{ if my \t = 5 { }; is t, 5, 'declared in a condition, after the block' }
is t, 1, 'the outer one is as it was';
{ my $f = { c }; constant c = 5; is $f(), 5, 'a constant' }
is c, 1, 'the outer constant';

throws-like 'sub g { my $f = { $nope }; my $nope = 5 }', X::Undeclared, 'without an outer variable it is undeclared';
throws-like 'my $v = 1; { say $v; my $v = 5 }', X::Redeclaration::Outer, 'a use in the block itself is refused';
