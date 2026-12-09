use Test;

plan 5;

# A BEGIN nested in a routine or a block whose literal EVAL text names only
# routines of the scopes around it runs at parse time: the routines are
# installed for the run, where the EVAL finds them (#20166, ADR-20414 A2).
# One whose text names a variable of those scopes, read or assigned, keeps
# its prologue position, which gives rakudo's answer too.

my ($routine, $multi, $read, $assigned, $after);

sub calls-routine { sub helper { 'eval' }; BEGIN $routine = EVAL 'helper()' }
is $routine, 'eval', 'EVAL reaches a routine of the scope';

sub calls-multi { multi sub mh(Int) { 'i' }; multi sub mh(Str) { 's' }; BEGIN $multi = EVAL q[mh(1) ~ mh('a')] }
is $multi, 'is', 'EVAL reaches a multi family of the scope';

sub reads-var { my $x = 1; BEGIN $read = EVAL q[$x.raku] }
is $read, 'Any', 'EVAL reads the static state of a scope variable';

sub assigns-var { my $x; BEGIN $assigned = EVAL q[$x = 5]; BEGIN $after = $x }
is-deeply ($assigned, $after), (5, 5), 'EVAL assigns a scope variable a later BEGIN reads';

nok (try &::('helper')).defined, 'the routine is not left installed outside its scope';
