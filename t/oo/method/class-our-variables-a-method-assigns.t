use Test;
use lib 't/lib';
use ClassWithAssignedOurs;

# The `our` variables of a class in a module file without a package are the
# class's own when a method of the class assigns them (#26156).

plan 9;

is @AssignedOurs::v, (50, 51), 'an array';
is $AssignedOurs::v, 7, 'a scalar';
is %AssignedOurs::v, { z => 1 }, 'a hash';
is AssignedOurs.read, '50 51 7 z', 'what a method reads';
is after-the-body, '[50, 51]', 'what the rest of the file reads';
AssignedOurs.store;
is AssignedOurs.read, '8 9 8 y', 'the method stores into them';
is @AssignedOurs::v, (8, 9), '... which the program sees';
@AssignedOurs::v.push(10);
is AssignedOurs.read, '8 9 10 8 y', 'a store of the program';
is of-the-file, '1 2 3 a', 'the variables of the file stay as they are';
