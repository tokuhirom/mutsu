use v6;
use lib 't/lib';
use Test;
use ReadsAndWritesItsExports;

# The first call that ran after the import put an old value over the variable:
# `say $plain; say $plain` printed "1" and "(Any)".

plan 10;

is $plain, 1, 'the value the module starts with';
print '';
is $plain, 1, 'the same after output';
is $typed, 1, 'a typed one';
change-exports();
is $plain, 5, 'the module writes it after the importer read it';
is $typed, 6, 'the typed one';
is $unset, 'set', 'one without a value';
$plain = 7;
is exports-inside(), '7,6,set', 'the module reads what the importer wrote';
change-exports();
is $plain, 5, 'the module writes it again';
$ReadsAndWritesItsExports::plain = 8;
is $plain, 8, 'a write through the qualified name';
is exports-inside(), '8,6,set', 'which the module reads too';
