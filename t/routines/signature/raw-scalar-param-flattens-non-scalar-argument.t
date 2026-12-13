use Test;

# An `is raw` `$` parameter binds the argument itself. A Scalar argument keeps
# its item, but an Array, List, Range, Seq, Hash or Set argument has no Scalar
# around it, so `my @a = $x` flattens it and `for $x` iterates it (#21427).

plan 18;

my @src = 1, 2, 3;
my $s = [1, 2];
my $y = (1, 2, 3);
my %h = a => 1, b => 2;

sub f($x is raw) { my @a = $x; @a.elems }
is f(@src), 3, 'an Array argument flattens';
is f(1..4), 4, 'a Range argument flattens';
is f((1, 2, 3)), 3, 'a List argument flattens';
is f((1, 2).Seq), 2, 'a Seq argument flattens';
is f(%h), 2, 'a Hash argument flattens';
is f(set(1, 2)), 2, 'a Set argument flattens';
is f($s), 1, 'a Scalar holding an Array stays one item';
is f($y), 1, 'a Scalar holding a List stays one item';
is f($(1, 2, 3)), 1, 'an itemized List stays one item';

sub g($x is raw) { my $n = 0; for $x { $n++ }; $n }
is g(@src), 3, 'for iterates an Array argument';
is g(1..5), 5, 'for iterates a Range argument';
is g($s), 1, 'for iterates a Scalar argument once';

class C { method m($x is raw) { my @a = $x; @a.elems } }
is C.m(@src), 3, 'a method parameter flattens an Array argument';
is C.m(1..3), 3, 'a method parameter flattens a Range argument';
is C.m($s), 1, 'a method parameter keeps a Scalar argument one item';

my &p = -> $x is raw { my @a = $x; @a.elems };
is p(1..2), 2, 'a pointy block parameter flattens a Range argument';

sub w($x is raw) { $x = 5 }
my $z = 1;
w($z);
is $z, 5, 'a Scalar argument is still written through';

sub v($x is raw) { my @a = $x; @a.elems }
is v([1, 2]), 2, 'an Array literal argument flattens';
