use v6.d;
use Test;

# A routine of a module, called through its code object, names the types of the
# scope it is written in, not those of the block that calls it (#25416).

plan 6;

module MM {
    class K { method o { 'outer' } }
    enum Mode <slow fast>;
    my $n = 1;
    sub f { K.o ~ '' }
    sub key { my $k = slow; $k.^name }
    sub count { state $c = 0; ++$c + $n }
    multi m(Int $x) { K.o ~ $x }
    multi m(Str $x) { K.o ~ $x }
    multi m(Int $x, Int $y) { K.o ~ ($x + $y) }
    our sub exported { K.o ~ '' }
    my &g = &f;
    our @got;
    {
        my class K { method o { 'inner' } }
        my enum Speed <quick slow>;
        @got.push: g(), &f(), (1, 'a').map(&m).join(' '), &m(1, 2);
        @got.push: (&key)();
        $n = 10;
        @got.push: ((&count)() xx 2).join(' '), count();
        @got.push: K.o;
    }
}

is @MM::got[^4], ('outer', 'outer', 'outer1 outera', 'outer3'), 'a class in the body of a routine';
is @MM::got[4], 'Mode', 'an enum key';
is @MM::got[5, 6], ('11 12', '13'), 'one state variable and one closed-over variable';
is @MM::got[7], 'inner', 'the block has its own class';

{
    my class K { method o { 'caller' } }
    is (&MM::exported)(), 'outer', 'called from another scope';
}

EVAL q:to/END/;
    module ME {
        class K { method o { 'outer' } }
        sub f { K.o ~ '' }
        our $r;
        { my class K { method o { 'inner' } }; $r = K.o ~ f() }
    }
    END
is $ME::r, 'innerouter', 'in an EVAL';
