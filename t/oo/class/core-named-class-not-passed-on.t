use Test;
use lib 't/lib';
use CoreNamed::Far;

# A module's class named like a core type is seen by the module's direct users
# only, not by the users of those (#23539).

plan 2;

is far(), 'mine', 'the module between sees the class';
nok Range.can('who'), '... and does not pass it on';
