use Test;
use lib 't/lib';

# A definite return value naming an enum value (`--> ASSIGN`) is the value of
# the declaring package's enum, even when another loaded module declares an
# enum with the same key (#21484, Trait::Traced). Expected answers are
# rakudo 2026.11's.

use DefiniteReturnEnumB;
use DefiniteReturnEnumA;

plan 6;

my $f = DefiniteReturnEnumA::f();
is $f, 'ASSIGN', 'a sub answers its own package\'s enum value';
ok $f ~~ DefiniteReturnEnumA::Type, '... of that package\'s enum';
is +$f, 0, '... with that enum\'s value';

my $g = DefiniteReturnEnumB::g();
is +$g, 2, "the other module's sub answers its own enum's value";

my $e = DefiniteReturnEnumA::make();
is $e.of, 'ASSIGN', 'a role method answers its package\'s enum value';
is "$e.kind() $e.of()", 'VARIABLE ASSIGN', '... interpolated';
