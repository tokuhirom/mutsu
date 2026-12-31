use Test;
use lib 't/lib';
use ClassLexicalsInModule;
use ClassLexicalsInFile;

# A class in a module reads and writes its own `my $c` or `our $c`, not the
# module's (#25921).

plan 21;

my $c = 1000;

is OwnMy.made, 5, 'a method reads the variable of its class';
is OwnMy.set, 6, '... assigns it';
is OwnMy.made, 6, '... and sees the new value';
is OwnMy.inc, 17, 'an increment, and an assignment in a closure';
is OwnMy.evaled, 17, 'an EVAL in a method';
is ClassLexicalsInModule::OwnMy::Inner.seen, 17, 'a class in the class reads it';
is file-c(), 100, 'the variable of the module is another one';
is OwnOur.inc, 71, 'an `our` variable of the class';
is OwnOur::add(), 76, '... also in a sub';
is OwnOur.inc, 77, '... and both write the same one';
is file-c(), 100, 'the variable of the module is still another one';
is Does.role-inc, 9, 'the variable of a role';
is Subs::inc(), 6, 'a sub of a class';
is Subs::made(), 6, '... and another one of it';
is file-c(), 100, 'the variable of the module has not changed';
is OwnNone.inc, 101, 'a class without one writes that of the module';
is file-c(), 101, '... and the module sees it';
is-deeply (PlainOwnMy.made, PlainOwnMy.set, PlainOwnMy.made, plain-file-c()), (5, 6, 6, 100),
    'the same in a file without `unit`';
is PlainOwnOur.inc, 71, '... for a class whose `our` variable is all it declares';
is plain-file-c(), 100, '... which leaves the variable of the file alone';
is $c, 1000, 'the variable of the program is another one';
