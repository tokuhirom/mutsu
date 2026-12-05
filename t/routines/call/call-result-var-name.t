use Test;

# #19967: `.VAR.name` on a call that returns the caller's container (an
# `is raw` routine or a bare block returning its topic) is the declared name
# of the variable that container belongs to, as on the variable itself.
plan 9;

my $q = 1;
sub r($x is raw) is raw { $x }

is r($q).VAR.^name, 'Scalar', 'the call returns the container';
is r($q).VAR.name, '$q', '.VAR.name names the caller variable';
my $other = 2;
is r($other).VAR.name, '$other', 'whichever variable was passed';
my \t = r($q);
is t.VAR.name, '$q', 'as through a sigilless binding';
is r($q).VAR.of.^name, 'Mu', '.VAR.of still answers the cell constraint';

my &id = { $_ };
is id($q).VAR.name, '$q', 'a block call preserves the caller variable name';
is (id($q)).VAR.name, '$q', 'parenthesizing the block call preserves its name';
is id($other).VAR.name, '$other', 'a block call names the variable passed to that call';
sub block-local-name() { my $local = 7; id($local).VAR.name }
is block-local-name(), '$local', 'a block call preserves a routine-local variable name';
