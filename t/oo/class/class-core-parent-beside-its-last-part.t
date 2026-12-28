use v6;
use Test;

# The parent `RakuAST::Name` is the core type, whatever the scope calls `Name`.

use lib 't/lib';
use experimental :rakuast;

plan 4;

{
    my class Name { method own { 'mine' } }
    my class Kid is RakuAST::Name { }
    ok Kid.^mro.map(*.^name).grep('RakuAST::Name'), 'a core parent beside a type of its last part';
    nok Kid.^can('own'), 'nothing is inherited from the other type';
}

{
    my $x = 5;
    my class Pack::Name is RakuAST::Name { method k { 7 } }
    my sub g { Pack::Name.k }
    is g(), 7, 'a class whose last part is that of its parent';
}

use QualifiedCoreParent :parents;
is parent-names(), 'RakuAST::Name', 'the same in a module whose EXPORT mentions the class';
