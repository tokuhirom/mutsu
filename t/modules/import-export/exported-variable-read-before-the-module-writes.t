use v6;
use lib 't/lib';
use ReadsAndWritesItsExports;

# The first call that ran after the import put an old value over the variable:
# `say $plain; say $plain` printed "1" and "(Any)". `use Test` hides that, so
# this file writes its TAP lines itself.

say '1..8';
say(($plain eqv 1 ?? 'ok 1' !! 'not ok 1') ~ ' - reading the variable after output');
say(($plain eqv 1 ?? 'ok 2' !! 'not ok 2') ~ ' - and once more');
say(($typed eqv 1 ?? 'ok 3' !! 'not ok 3') ~ ' - a typed one');
change-exports();
say(($plain eqv 5 ?? 'ok 4' !! 'not ok 4') ~ ' - the module writes it after the importer read it');
say(($typed eqv 6 ?? 'ok 5' !! 'not ok 5') ~ ' - the typed one');
say(($unset eqv 'set' ?? 'ok 6' !! 'not ok 6') ~ ' - one without a value');
$plain = 7;
say((exports-inside() eq '7,6,set' ?? 'ok 7' !! 'not ok 7') ~ ' - the module reads what the importer wrote');
$ReadsAndWritesItsExports::plain = 8;
say(($plain eqv 8 ?? 'ok 8' !! 'not ok 8') ~ ' - a write through the qualified name');
