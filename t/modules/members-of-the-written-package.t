use Test;

# `P` of `$P::q`, `P::q()` and `P::I` is the package of the scope that wrote
# the name, whatever `P` the calling scope declares (#24689).
plan 14;

package P {
    our $q = 1;
    our @l = 1, 2;
    our sub r { 'outer' }
    class I { method v { 'outer' } }
}
sub scalar { $P::q }
sub elements { @P::l }
sub routine { P::r() }
sub type { P::I.v }
sub nested { { $P::q }() }
sub mapped { (map { $P::q }, 1..2).eager }
sub default($x = $P::q) { $x }
class K { method m { $P::q } }
my $closure = { $P::q };

{
    my package P {
        our $q = 2;
        our @l = 3;
        our sub r { 'inner' }
        class I { method v { 'inner' } }
    }
    is scalar(), 1, 'a scalar in a sub';
    is-deeply elements().List, (1, 2), 'an array';
    is routine(), 'outer', 'a sub';
    is type(), 'outer', 'a class';
    is nested(), 1, 'in a block of the sub';
    is-deeply mapped().List, (1, 1), 'in a block that map runs';
    is default(), 1, 'in the default of a parameter';
    is K.m, 1, 'in a method';
    is $closure(), 1, 'in a closure';
    is $P::q, 2, 'the scope itself has its own';
    is P::r(), 'inner', '... and its own sub';
}

{
    my package L { our $q = 1; our @l = 1 }
    sub store { $L::q = 5; $L::q++; @L::l.push(7) }
    sub read { ($L::q, @L::l.List) }
    {
        my package L { our $q = 2; our @l = 2 }
        store();
        is $L::q, 2, 'a store in a sub leaves the package of its caller alone';
        is-deeply @L::l.List, (2,), '... and so does a push';
    }
    is-deeply read(), (6, (1, 7)), '... and reaches its own';
}
