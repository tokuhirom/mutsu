use Test;

# `class K does CP` of an imported role composes the role; it is not an
# `is CP` pun, so the role's own pun keeps its attributes (#20512).

plan 6;

use lib 't/lib';
use DoesImportedRolePun;

class K does CP { }

is CP.new(contexts => (1, 2)).contexts.raku, '[1, 2]', 'a pun coerces a List into its array attribute';
is CP.new(contexts => [1]).contexts.raku, '[1]', 'and does not itemize an Array';
is CP.new(contexts => [1, 'a']).kinds, 'Int,Str', 'its elements iterate one by one';
is DoesImportedRolePun::CP.new(contexts => [3]).contexts.raku, '[3]', 'the qualified name puns the same';
is K.new(contexts => [1]).contexts.raku, '[1]', 'the class that does it';
ok K.new ~~ CP, 'the class does the role';
