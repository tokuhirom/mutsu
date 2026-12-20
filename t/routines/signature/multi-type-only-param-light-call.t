use Test;
use lib $*PROGRAM.parent(3).add('lib');
use ImportedTypeOnlyMulti;

# A multi candidate with a bare type and no target (`multi f(Int)`) binds on
# the light call path, both in its own file and when its family is imported
# from a module (#22860). The light check must agree with the general binder
# for every argument.

plan 12;

is numerical(1/2, Num), 'num:0.5', 'imported winner with a bare type parameter';
is numerical(3, Num), 'num:3', 'imported winner, Int argument';
is numerical(1/4, Rat), 'wp:named:0.25', 'another candidate wins for another type';
is (^3).map({ numerical($_ + 1, Num) }).join(','), 'num:1,num:2,num:3', 'repeated calls';

class L is Int { }
is kind(Int), 'int', 'imported: core type object';
is kind(L), 'int', 'imported: a subclass type object of the bare type';
is kind('x'), 'str', 'imported: instance';
is kind(Any), 'mu', 'imported: no bare-type candidate accepts Any';

multi local(Int) { 'int' }
multi local(Mu $x) { 'mu' }
is local(L), 'int', 'same file: subclass type object';
is local(42), 'int', 'same file: instance';
is local(Num), 'mu', 'same file: other type object';

sub native-str(str $s) { $s }
dies-ok { native-str(Str) }, 'a native str parameter still rejects the Str type object';
