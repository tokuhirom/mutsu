use Test;

# https://github.com/tokuhirom/mutsu/issues/23611
# A slice that a routine or a block returns, or is given, is a List of the
# elements' containers.

plan 27;

{ my @a = 1, 2; sub f { @a[0, 1] }; my $l = f(); @a[0] = 9; is $l, (9, 2), 'a later write is seen' }
{ my @a = 1, 2; sub f { return @a[0, 1] }; my $l = f(); @a[0] = 9; is $l, (9, 2), 'with `return`' }
{ my @a = 1, 2; sub f { @a[0, 1] = 3, 4 }; my $l = f(); @a[0] = 9; is $l, (9, 4), 'an assignment to the slice' }
{ my %h = a => 1, b => 2; sub f { %h<a b> }; my $l = f(); %h<a> = 9; is $l, (9, 2), 'of a hash'; (f())[1] = 7; is %h<b>, 7, 'written' }
{ my @a = 1, 2; sub f { @a[0, 1] }; $_ = 5 for f(); is @a, [5, 5], 'looped over'; f() = 7, 8; is @a, [7, 8], 'assigned to' }
{ class D { has @.l; method m { @!l[0, 1] }; method s { @!l[0] = 9 } }; my $d = D.new(l => [1, 2]); my $l = $d.m; $d.s; is $l, (9, 2), 'of an attribute' }
{ my @a = 1, 2; my &f = { @a[0, 1] }; my $l = f(); @a[0] = 9; is $l, (9, 2), 'a block' }
{ my @a = 1, 2; my &f = -> $i { @a[$i .. 1] }; my $l = f(0); @a[0] = 9; is $l, (9, 2), 'a range' }
{ my @a = 1, 2; sub f { @a[*] }; my $l = f(); @a[0] = 9; is $l, (9, 2), 'all of it' }
{
    my @a = 1, 2;
    sub f($i) { if $i { @a[0, 1] } else { @a[1, 0] } };
    my $l = f(1); @a[0] = 9; is $l, (9, 2), 'in an `if`';
    $l = f(0); @a[0] = 8; is $l, (2, 8), 'in an `else`';
}
{ my @a = 1, 2; sub f(--> List) { @a[0, 1] }; my $l = f(); @a[0] = 9; is $l, (9, 2), 'with a return type' }
{ my @a = 1, 2; sub f { @a[0, 1] }; my @l = f(); @a[0] = 9; is @l, [1, 2], 'an Array copies' }
{ my @a = 1, 2; sub f { @a[0, 1] }; my ($p, $q) = f(); @a[0] = 9; is $p, 1, 'a list declaration copies' }
{ sub f { my @a = 1, 2; @a[0, 1] }; is-deeply f(), (1, 2), 'of an array of its own' }
{ sub f { my @a = 1, 2; my $l = @a[0, 1]; @a[0] = 3; $l }; is f(), (3, 2), 'through a scalar' }

{ my @a = 1, 2; sub g($x) { @a[0] = 7; $x }; is g(@a[0, 1]), (7, 2), 'an argument sees the write of the callee' }
{ my @a = 1, 2; sub g($x) { @a[0] = 7; $x }; is g(@a[*]), (7, 2), 'all of it' }
{ my @a = 1, 2; my $s = 1; sub g($x) { @a[0] = 7; $x }; is g(@a[0 .. $s]), (7, 2), 'a range' }
{ my @a = 1, 2; sub g(@x) { @a[0] = 7; @x }; is g(@a[0, 1]), (7, 2), 'an @ parameter' }
{ my @a = 1, 2; sub g(*@x) { @a[0] = 7; @x }; is g(@a[0, 1]), (1, 2), 'a slurpy copies' }
{ my @a = 1, 2; class E { method g($x) { @a[0] = 7; $x } }; is E.g(@a[0, 1]), (7, 2), 'of a method' }
{ my @a = 1, 2; my &k = -> $x { @a[0] = 7; $x }; is k(@a[0, 1]), (7, 2), 'of a block' }
{ my int @a = 1, 2; sub f { @a[0, 1] }; is-deeply f().List, (1, 2), 'a native array' }
{ my @a = 1, 2; sub f { @a[0, 5] }; f(); is @a.elems, 2, 'a missing element is not made' }
