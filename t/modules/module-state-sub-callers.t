use Test;
use lib 't/lib';
use StateSubCallers;

# A module's routine has one `state`, whoever calls it: the program, a method
# or the default of an attribute (#23548).

plan 8;

is count(), 1, 'called by the program';
is Counted.new.n, 2, 'by an attribute default';
is count(), 3, 'by the program again';
is Counted.new.again, 5, 'by a method';
is &count(), 6, 'through the code object';

ok token('a') === Counted.new.token, 'a stored object is the same one';
ok handler(Int) === Counted.new.handler, 'and so is stored code';

my @objects = Counted.new, Counted.new;
handler(Int);
ok ([eqv] @objects».handler), 'two objects got the same code';
