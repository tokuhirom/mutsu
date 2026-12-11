use Test;

# A `BEGIN` a role of the unit's top level keeps in its body (it reads
# `$?ROLE`) runs when the prologue declares the role, so a later `BEGIN`
# nested in a routine still runs at BEGIN time, in source order, and writes
# the unit's variable, also behind a run-time statement (#21005). Checked
# against rakudo.

plan 3;

my @log;
role N { BEGIN @log.push: 'n ' ~ $?ROLE.^name }
my $rt = 'rt';
my $count;
sub declares { BEGIN $count++; 1 }
sub f { BEGIN @log.push: 'f' }
role M { BEGIN @log.push: 'm ' ~ $?ROLE.^name }
sub g { BEGIN @log.push: 'g' }

is $count, 1, 'a routine BEGIN writes a unit scalar declared after a run-time statement';
is-deeply @log, ['n N', 'f', 'm M', 'g'], 'the BEGINs ran in source order';
is $rt, 'rt', 'the run-time statement ran';
