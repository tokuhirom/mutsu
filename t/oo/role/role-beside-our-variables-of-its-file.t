use Test;
use lib 't/lib';
use FileWithOurs;

# The `our @v` of a file is another variable than the `my @v` of a class in it,
# also when the class does a role and when its methods assign the whole array.

plan 11;

is read, '1 2 a', 'a routine of a module reads the file\'s variables';
add;
is read, '1 2 7 a z', '... and stores into them';
is HasItsOwn.store, '7 8 c', 'a method of the class assigns its own';
is read, '1 2 7 a z', '... and leaves the file alone';
is HasItsOwn.seen, '1 2 7 a z', 'the method of the role means the file\'s';

our @w = 1, 2;
our %w = a => 1;
role Names { method seen { "@w[] %w.keys()" } }
class Own does Names { my @w = 50; my %w = b => 1; method store { @w = 7, 8; %w = c => 1; "@w[] %w.keys()" } }
class Plain { my @w = 50, 51; @w = 60, 61; method seen { ~@w } }
is "@GLOBAL::w[] %GLOBAL::w.keys()", '1 2 a', 'the package variables of a program';
is Own.store, '7 8 c', 'a method of the class';
is "@GLOBAL::w[] %GLOBAL::w.keys()", '1 2 a', '... leaves them alone';
is Own.seen, '1 2 a', 'the method of the role';
is Plain.seen, '60 61', 'a class without a role that assigns in its body';
@w = 3, 4;
is "@w[] @GLOBAL::w[]", '3 4 3 4', 'an assignment of the program reaches both names';
