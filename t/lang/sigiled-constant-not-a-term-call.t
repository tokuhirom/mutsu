use Test;
use lib $*PROGRAM.parent(2).add('lib-sigiled-constant-export');

# From the Time::Repeat distribution: `constant $hhmm is export` (imported)
# and a `my sub hhmm($h, $m)` called from a sub declared above it. A `$`
# constant declares the variable, never a term, but its bare name was
# registered as one, so `hhmm(...)` became a term call with no arguments.
plan 7;

use SigConst::Pattern;

sub split-time($t) { $t ~~ $hhmm; hhmm(~$0, ~$1) }
my sub hhmm($h, $m) { "$h:$m" }
is split-time('1234'), '12:34', 'an imported $ constant does not hide a later routine of its name';
is hhmm('09', '30'), '09:30', 'a direct call after the declaration';
ok '0945' ~~ $hhmm, 'the imported constant is still the variable';
is @hours.elems, 2, 'an imported @ constant too';

constant $x = 5;
sub calls-x { x(3) }
sub x($a) { "x$a" }
is calls-x(), 'x3', 'a local $ constant does not hide a routine called before its declaration';
is $x + 1, 6, 'the constant reads as its variable';
is EVAL('constant $y = 1; my $r = y(2); sub y($v) { "y$v" }; $r'), 'y2', 'a forward call at the top level';
