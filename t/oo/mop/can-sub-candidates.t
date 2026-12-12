use Test;

# `.can` on a code object lists one method object per class of its MRO that
# declares the name, as rakudo does (#20624).

plan 12;

sub f($x) { $x }

sub owners($name) { &f.can($name).map(*.package.^name).join(' ') }

is owners('cando'), 'Routine Code', 'cando: Routine and Code';
# rakudo's raku/gist candidates are multis whose .package reads Mu, so only
# their number is compared.
is &f.can('raku').elems, 3, 'raku: Routine, Block and Mu';
is &f.can('gist').elems, 2, 'gist: Routine and Mu';
is owners('WHY'),   'Block Mu', 'WHY: Block and Mu';

is Int.can('WHY').elems, 1, 'a type object finds Mu.WHY';
is Block.^lookup('WHY').package.^name, 'Block', 'Block declares WHY';

# Routine.cando answers the whole multi family; Code.cando only the code
# object's own signature.
multi m(Int $x) { 1 }
multi m(Str $x) { 2 }
is &m.cando(\(1)).elems, 1, 'Routine.cando on a multi: the Int candidate';
is &m.cando(\('a'))[0]('x'), 2, 'Routine.cando on a multi: the Str candidate';

my $b = -> Int $x { $x };
is $b.cando(\(1)).elems, 1, 'Code.cando: a block whose signature binds';
is $b.cando(\('a')).elems, 0, 'Code.cando: a block whose signature does not bind';

#| documented
sub g { }
is ~&g.WHY, 'documented', '.WHY still answers the declarator doc';
is $b.WHY.raku, 'Nil', '.WHY of an undocumented block is Nil';
