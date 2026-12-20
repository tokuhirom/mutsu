use Test;

# #22901: an exported `our proto` is reached by its qualified name; its
# candidates must still form a dispatcher (`callsame`/`nextsame`) and an
# `is rw` argument must still be written back to the caller's variable.

plan 9;

use lib $*PROGRAM.parent(3).add('lib-exported-our-proto');
use OurProtoDispatch;

is kind(3), 'int:num', 'callsame in an imported our-proto candidate';
is OurProtoDispatch::kind(3), 'int:num', 'callsame through the qualified call';
is kind(1.5), 'num', 'the other candidate';

my $n = 1;
bump($n);
is $n, 2, 'is rw writes back through the imported our proto';
OurProtoDispatch::bump($n);
is $n, 3, 'is rw writes back through the qualified call';

my $s = 'a';
tag($s);
is $s, 'a!', 'is rw with two typed candidates (Str)';
my $i = 5;
tag($i);
is $i, 6, 'is rw with two typed candidates (Int)';

my $c = 0;
chain($c);
is $c, 11, 'nextsame carries the is rw container to the next candidate';

module Inner {
    our proto k(|) {*}
    multi k(Int $x) { "int:" ~ callsame() }
    multi k(Numeric $x) { "num" }
}
is Inner::k(3), 'int:num', 'callsame through a qualified in-file our proto';
