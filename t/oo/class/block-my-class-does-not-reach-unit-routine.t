use Test;

plan 7;

# A routine reads the `my` class of the scope it is written in. A block
# that declares a class of the same spelling and calls the routine does not
# retarget it, during the block or after it (#22076).

my class K { method n { 1 } }
sub g { K.n }
{
    my class K { method n { 2 } }
    is g(), 1, 'a block-scoped class does not reach the unit routine';
    is K.n, 2, 'the block sees its own class';
}
is g(), 1, 'the routine still reads the unit class after the block';
is K.n, 1, 'and so does the unit';

sub h {
    my class K { method n { 3 } }
    K.n
}
is h(), 3, "a routine's own class is the nearer one";

{
    my class L { method n { 'outer' } }
    sub r { L.n }
    sub call-it { my class L { method n { 'inner' } }; r() }
    is call-it(), 'outer', 'a routine written in a block reads that block\'s class';
}

my $c = -> { K.n };
{
    my class K { method n { 4 } }
    is $c(), 1, 'a closure reads the class where it was written';
}
