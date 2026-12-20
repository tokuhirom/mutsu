use Test;

# #22906: an @/% name bound to something that is not a real Array/Hash has
# no container of its own, so `.VAR` is the bound object (rakudo).

plan 11;

sub r(@c) { @c.VAR.^name }
is r((1,)), 'List', '@ parameter given a List';
is r((1,).Seq), 'List', '@ parameter given a Seq';
is r([1]), 'Array', '@ parameter given an Array';

my @t := (1, 2);
is @t.VAR.^name, 'List', 'my @t := (1, 2)';
my @s := 1..3;
is @s.VAR.^name, 'Range', 'my @s := 1..3';
my @a = 1;
is @a.VAR.^name, 'Array', 'my @a = 1';

sub f(%m) { %m.VAR.^name }
is f(Map.new((a => 1))), 'Map', '% parameter given a Map';
is f({a => 1}), 'Hash', '% parameter given a Hash';
my %h := Map.new((a => 1));
is %h.VAR.^name, 'Map', 'my %h := Map.new(...)';
my %g = a => 1;
is %g.VAR.^name, 'Hash', 'my %g = ...';

sub q(@c) { @c.VAR.name }
is q(@a), '@a', 'an Array parameter still reports its descriptor name';
