use v6.e.PREVIEW;
use Test;

# From 6.e on, the lexical stashes list what `OUR::` holds.

plan 9;

our @declared = 1;
OUR::<$stored> = 3;
{
    my $here = 2;
    ok ::.keys.grep('$stored'), ':: lists a variable stored through OUR::';
    ok LEXICAL::.keys.grep('$stored'), 'LEXICAL:: lists it';
    nok MY::.keys.grep('$stored'), 'MY:: does not list it';
    ok ::.keys.grep('@declared'), ':: lists an our variable';
    ok ::.keys.grep('$here'), ':: lists a lexical';
    is ::{'$stored'}, 3, ':: answers its value';
}
module M {
    OUR::<$inner> = 5;
    our sub names { ::.keys }
    our sub value { ::<$inner> }
}
ok M::names().grep('$inner'), 'in a package, :: lists the variable of the package';
is M::value(), 5, 'and answers its value';
nok ::.keys.grep('$inner'), 'outside of the package it is not listed';
