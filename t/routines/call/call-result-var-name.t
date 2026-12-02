use Test;

# #19967: `.VAR.name` on a call that returns the caller's container (an
# `is raw` routine returning its raw parameter) is the declared name of the
# variable that container belongs to, as `.VAR.name` on the variable itself.
plan 5;

my $q = 1;
sub r($x is raw) is raw { $x }

is r($q).VAR.^name, 'Scalar', 'the call returns the container';
is r($q).VAR.name, '$q', '.VAR.name names the caller variable';
my $other = 2;
is r($other).VAR.name, '$other', 'whichever variable was passed';
my \t = r($q);
is t.VAR.name, '$q', 'as through a sigilless binding';
is r($q).VAR.of.^name, 'Mu', '.VAR.of still answers the cell constraint';
