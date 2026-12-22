use Test;

# A variable a variable trait's argument declares belongs to the scope of the
# declaration the trait is on, and is ordered there like any other (#22508).

plan 18;

multi sub trait_mod:<is>(Variable:D \v, :$probe! is raw) { $probe = 42; }
multi sub trait_mod:<is>(Variable:D \v, :@lst!) { @lst[0] = 1 }
multi sub trait_mod:<is>(Variable:D \v, :$pair!) { $pair[0] = 7; }
multi sub trait_mod:<is>(Variable:D \v, :$quiet! is raw) { }

my @c is probe(my $zz);
is $zz, 42, 'unit: the value the handler wrote is seen';
$zz = 5;
is $zz, 5, 'unit: the variable is writable afterwards';

my @t is probe(my Int $typed);
is $typed, 42, 'a typed declaration takes the value';
is-deeply $typed.VAR.of, Int, 'and keeps its type';

my @e is lst(my @l);
is-deeply @l, [1], 'an array declaration';

my @f is pair((my $a, my $b));
is $a, 7, 'the first of two declarations in a list';
nok $b.defined, 'the second of two declarations in a list';

my $x is probe(my $y) = 3;
is $x, 3, 'the traited variable is initialized';
is $y, 42, 'next to the declared one';

{
    my @d is probe(my $in-block);
    is $in-block, 42, 'in a block';
}

sub routine { my @d is probe(my $q); $q++; $q }
is routine(), 43, 'in a routine';

class C { my $d is probe(my $w); method m { $w } }
is C.m, 42, 'in a class body';

my @seen;
for 1, 2 { my $d is probe(my $l); @seen.push: $l }
is @seen[0], 42, 'in a loop body';

my @g is quiet(my $init = 5);
is $init, 5, 'an initialized declaration';

my @h is quiet({ my $hidden = 3; $hidden });
throws-like '$hidden', X::Undeclared, 'a closure argument keeps its own declarations';

my $pre = 'multi sub trait_mod:<is>(Variable:D \v, :$still! is raw) { }; ';
throws-like $pre ~ 'say $u; my @c is still(my $u);', X::Undeclared,
    symbol => '$u', 'a use before the declaration is rejected';
throws-like $pre ~ '{ my @c is still(my $u); }; $u', X::Undeclared,
    'a use after the scope is rejected';
lives-ok { EVAL $pre ~ 'my @c is still(my $u); $u' }, 'a use after the declaration is accepted';
