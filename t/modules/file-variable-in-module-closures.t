use Test;
use lib 't/lib';
use FileVariableInClosures;

# A closure that a routine of a module makes uses the module's own `$n`, also
# when the program has a variable of that name in a closure of its own.

plan 52;

my $n = 1;
my $u = 1;
my &around = { $n++; $u++ };

sub in-module(&code, $expected, $left, $what) {
    reset-n;
    is code(), $expected, $what;
    is n(), $left, "$what: what the module has after it";
}

in-module { stepped }, 102, 102, 'a block that steps it';
in-module { read }, 100, 100, 'a block that reads it';
in-module { interpolated }, 'x100', 100, 'a string in a block';
in-module { assigned }, 5, 5, 'a block that assigns to it';
in-module { added }, 105, 105, 'a block with +=';
in-module { mapped }, 103, 103, 'a .map block';
in-module { a-sub }, 101, 101, 'an anonymous sub';
in-module { nested }, 101, 101, 'a block in a block';
in-module { thrice }, 104, 104, 'three blocks deep';
in-module { looped }, 102, 102, 'a block made in a loop';
in-module { pointy }, 103, 103, 'a pointy block';
in-module { my &k = escaping; k(); k() }, 101, 102, 'a block the routine returns';
in-module { by-default }, 100, 101, 'a block in the default of a parameter';
in-module { handed(-> $x { $n += $x }) }, 102, 102, 'beside a block of the program';
is $n, 202, 'which stored into the variable of the program';
$n = 1;
in-module { own }, 8, 100, 'a variable of the routine';
in-module { parameter(8) }, 8, 100, 'a parameter of the routine';
in-module { inner-own }, 101, 101, 'beside a variable of an inner block';
in-module { lazily.eager.join(',') }, '100,101', 102, 'a lazy gather';
in-module { candidate(1) }, 102, 102, 'a multi candidate';
in-module { Maker.m }, 102, 102, 'a method';
in-module { inner }, 10, 100, 'a package of the file with its own variable';
is inner-mapped(), '11 100', '... and in a .map block';

{
    my $n = 50;
    my &w = { $n++ };
    w();
    in-module { stepped }, 102, 102, 'called from a block with such a variable';
    in-module { mapped }, 103, 103, '... with a .map block';
    is $n, 51, 'which keeps its value';
}
sub caller-sub {
    my $n = 60;
    my &w = { $n++ };
    w();
    is stepped(), 105, 'called from a sub with such a variable';
    is $n, 61, 'which keeps its value';
}
caller-sub;

is "$n $u", '1 1', 'the variables of the program';
