use Test;

# The role a trait handler mixes into one routine was also taken for the next
# routine whose handler returned something else, and `&name` lost its wrapper.

plan 5;

role description { has $.description is rw }
multi trait_mod:<is>(Routine $r, description, $arg) { $r does description($arg) }
multi trait_mod:<is>(Routine $r, :$times!) { $r.wrap(-> |c { $times * callsame }) }

sub by-role($x) is description('computes') { $x }
sub doubled($x) is times(2) { $x }

is &by-role.description, 'computes', 'the role is mixed into its routine';
nok &doubled ~~ description, 'not into the next one';
is doubled(3), 6, 'a wrapped routine called by name';
is &doubled(3), 6, 'called as &name(...)';
is &doubled.(3), 6, 'called as &name.(...)';
