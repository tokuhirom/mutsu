use Test;

# A BEGIN in a block sees the block's `my class` declared with a header
# (`:ver<...>`) even when an earlier BEGIN of the unit was left to the
# prologue (#22141).

plan 4;

# A grammar with a token is not composed at parse time, so this BEGIN is kept
# in the unit prologue, and so are the nested BEGINs after it.
grammar G { token TOP { a } }
my $g = BEGIN G.^name;
is $g, 'G', 'the prologue-kept BEGIN';

{
    my class L4:ver<4> { method v { 4 } }
    my $name = BEGIN L4.^name;
    my $v    = BEGIN L4.v;
    is $name, 'L4', 'a nested BEGIN sees the headered lexical class';
    is $v, 4, 'and calls its method';
}

my class L:ver<3> { method v { 3 } }
{
    my class L:ver<5> { method v { 5 } }
    my $v = BEGIN L.v;
    is $v, 5, 'the inner headered class shadows the outer one';
}
