use v6.e.PREVIEW;
use lib 't/lib';
use Test;

# A module's `sub EXPORT` that reads `$*CU` gets the unit parsed so far, also
# when a later `use` of the unit activates a slang the parse has not reached
# yet (#20118, Qwiratry's `Aggregate::Driver` before `Aggregate::AggSub`).
# The CHECK phaser it pushes runs. Checked against rakudo (RakuAST frontend).

use CuCheckPhaserExport;
use MetaObjectBlockSlang;

plan 3;

my $f = mk { 42 };

ok cu-at-export(), '$*CU is defined when the module exports';
ok check-ran(), 'the CHECK phaser it pushed ran';
is $f(), 42, 'and the later slang still applies';
