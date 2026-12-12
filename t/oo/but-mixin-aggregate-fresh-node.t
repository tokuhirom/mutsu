use Test;

# `@a but R` is `@a.clone.does(R)`: a fresh array or hash that carries the
# composition, leaving the original's elements and type alone (ADR-20967).

plan 16;

role R { has $.n is rw = 1; method r { 7 } }
role S { method s { 8 } }

my @a = 1, 2;
my $b = @a but R;
is $b.^name, 'Array+{R}', 'the copy has the role';
is @a.^name, 'Array', 'the original does not';
is $b.r, 7, 'the role method dispatches';
nok $b === @a, 'the copy is a new object';
$b.push(3);
is @a.elems, 2, "a push on the copy leaves the original's elements alone";
is $b.elems, 3, 'and grows the copy';

my $c = $b;
is $c.^name, 'Array+{R}', 'a holder of the copy sees the role';
$c.n = 5;
is $b.n, 5, 'role attribute state is shared by holders of the copy';

my %h = a => 1;
my $hb = %h but R;
is $hb.^name, 'Hash+{R}', 'a hash copy has the role';
is %h.^name, 'Hash', 'the original hash does not';
$hb<b> = 2;
nok %h<b>:exists, "a store into the hash copy leaves the original's keys alone";

is ((1, 2) but R).^name, 'List+{R}', 'a List copy';
is ([1, 2] but R).^name, 'Array+{R}', 'an anonymous array';
is ($b but S).^name, 'Array+{R}+{S}', 'but on a composed copy accumulates on a new copy';
is $b.^name, 'Array+{R}', 'and leaves the copy it started from alone';
is (@a but (R, S)).^name, 'Array+{R,S}', 'a role list in one application';
