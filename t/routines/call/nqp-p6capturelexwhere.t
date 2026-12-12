use v6;
use Test;
use nqp;

# `nqp::p6capturelexwhere($code)` attaches a code object to the nearest running
# frame of its static outer and answers it. A mutsu closure captured its
# creating frame when it was made, so the code object comes back as it is,
# still closing over the same lexicals; a non-code operand comes back
# unchanged, as in rakudo (#11505).

plan 6;

sub f() { 42 }
ok nqp::eqaddr(nqp::p6capturelexwhere(&f), &f), 'a routine comes back as itself';
is nqp::p6capturelexwhere(&f)(), 42, 'and still runs';

sub make($v) { my $x = $v; sub () { $x } }
my $c := make(7);
is nqp::p6capturelexwhere($c)(), 7, 'a closure keeps the frame it captured';

my $d := nqp::getattr(&f, Code, '$!do');
lives-ok { nqp::p6capturelexwhere($d) }, 'a code ref is accepted';

is nqp::p6capturelexwhere("str"), 'str', 'a non-code operand comes back unchanged';
is nqp::p6capturelexwhere(Int).raku, 'Int', 'so does a type object';
