use Test;
use lib 't/lib';

# Of two modules that each replace the `class` metaclass, the one used last
# is in force (#23551).

plan 1;

BEGIN my @composed;
BEGIN PROCESS::<@COMPOSED> := @composed;
use ClassHowFirst;
use ClassHowSecond;
class Made { }
is @composed.tail, 'Second', 'the metaclass of the later use composes the class';
