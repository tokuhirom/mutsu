use Test;
use lib 't/lib';
use UnitConstants;
use FileConstants;

# The routines of a loaded module cannot write its constants (#26074).

plan 22;

my %tries = tries();
is %tries.elems, 10, 'every form was tried';
is %tries{$_}, 'refused', "a constant of a unit module: $_" for %tries.keys.sort;
is constants(), '9|4|3|[1, 2]', 'the constants have their values';
is change(), '6 1 2 3', 'a variable of the module and the items of an Array can change';

is file-tries().join(' '), 'refused refused refused refused', 'a constant of a file without unit';
is file-constant(), 9, 'and it has its value';
is $file-constant, 9, 'also in the program';
is ((try { $file-constant = 3; 1 }) // 'refused'), 'refused', 'which cannot write it';

{
    my $k = 1;
    $k++;
    my sub more { $k++ }
    more();
    is $k, 3, 'a variable of the program with the name of a constant';
    is constants(), '9|4|3|[1, 2, 3]', 'is another one';
}

ok typed() === Int, 'an `our Int $x` of a module starts as the type object';
is set-typed('zz'), 'refused', 'and checks what it is given';
set-typed(4);
is typed(), 4, 'a value of the type goes in';
