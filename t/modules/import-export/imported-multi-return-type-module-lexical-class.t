use Test;
use lib $*PROGRAM.parent(3).add('lib-multi-return-module-lexical-class');

# From the Operator::dB distribution: an exported `multi` whose return type is
# a `my class` of the module's `unit package` (`--> Decibel`) failed its own
# return check ("expected Decibel but got Operator::dB::Decibel") when called
# from the importer. An imported multi runs through its code object, whose
# return check resolved the type name in the caller's scope.
plan 5;

use RetMod::Dec;

is (3dB).y, 0.3, 'an imported multi postfix returns the module\'s lexical class';
is make-dec(2).y, 2, 'an imported multi sub does too';
is make-dec('5').y, 5, 'with a :D smiley on the return type';
is only-dec().y, 7, 'an only sub already did';
throws-like { wrong() }, X::TypeCheck::Return, 'a wrong return value still fails the check';
