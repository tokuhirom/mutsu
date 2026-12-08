use Test;
use lib 't/lib';

# A module keeps the family its own `use` imported, even when the program
# later imports another module's same-named proto (#20433;
# LLM::RetrievalAugmentedGeneration's `&euclidean-distance`).

plan 5;

use ImportedProtoKept::User;
use ImportedProtoKept::Other;

is ImportedProtoKept::User.by-value, 'own', 'a &name value inside the module';
is ImportedProtoKept::User.by-name, 'own', 'a by-name call inside the module';
is ipk(1, 2), 'other', "the program's own import is the other family";

proto sub grows(|) {*}
multi sub grows(Int $x) { 'int' }
my &g = &grows;
multi sub grows(Str $x) { 'str' }
is g('a'), 'str', 'a family that grew since the capture still dispatches by name';
is g(1), 'int', '... and keeps its first candidate';
