use v6;
use Test;

# `.bless` on an object that carries roles makes a fresh object of the same
# type: the instance of a role with a defaulted parameter (made through
# `Fd.bless`), and a `$obj but R` mixin. Found with the Future distribution,
# whose `$f.bless` died with "bless can only be called on a class or
# instance". Identical under raku.

plan 8;

role Fd[::T = Any] { has $.x = 5 }
role Fe { has $.x }
role R { has $.y = 7 }
class C { has $.z }

my $b = Fd.bless(x => 1);
my $fresh = $b.bless;
is $fresh.^name, "Fd", "pun instance of a defaulted role blesses its type";
is $fresh.x, 5, "the fresh object takes the attribute default";
ok $fresh ~~ Fd, "it does the role";

is Fe.bless(x => 2).bless(x => 9).x, 9, "plain role pun instance";

my $m = C.new(z => 1) but R;
my $n = $m.bless(z => 3);
is $n.^name, 'C+{R}', "a mixin blesses the mixin type";
is $n.z, 3, "named arguments reach the base class";
is $n.y, 7, "the role attribute takes its default";
ok $n ~~ R, "the fresh object does the role";
