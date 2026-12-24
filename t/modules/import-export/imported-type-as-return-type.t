use Test;
use lib 't/lib';
use ImportedTypeAsResult;

# A type imported from a package of a module is the type a signature names.

plan 2;

my $made = ImportedTypeAsResult.make;
is $made.a, 1, 'an imported type is a return type';
is ImportedTypeAsResult.take($made), 1, '... and a parameter type';
