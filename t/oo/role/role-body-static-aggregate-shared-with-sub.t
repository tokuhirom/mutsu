use Test;
use lib 't/lib';
use RoleBodyStaticTagged;

# A role body's `sub` that runs before the role is composed (an exported
# attribute trait) stores into the body's static `my @x` / `my %h`; the
# composed methods read what it stored. As on rakudo, a composition clones
# the static lexicals, sharing their storage once they hold anything
# (#21505, Algorithm::Genetic's mutator registry).

plan 7;

# The traits run while the classes are compiled, before any test runs.
class C does RoleBodyStaticTagged { has $.x is tagged(1); }
class D does RoleBodyStaticTagged { has $.y is tagged(2); }

is C.new.seen, 2, 'method reads what the traits stored into my @seen';
is C.new.by-name, '$!x,$!y', 'method reads what the traits stored into my %by-name';
is D.new.seen, 2, 'a later class sees the same stores';
is D.new.by-name, '$!x,$!y', 'the hash storage is shared too';
ok C.new.seen == D.new.seen, 'both classes share one storage';

# An aggregate nothing stored into before composition stays per class.
role Counter { my @hits; method hit { @hits.push(1); @hits.elems } }
class E does Counter {}
class F does Counter {}
is E.new.hit, 1, 'first class counts its own hits';
is F.new.hit, 1, 'second class has its own aggregate';
