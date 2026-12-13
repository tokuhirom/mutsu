use Test;

plan 10;

# A mainline block's `my class`/`my role` is the block's own lexical: a
# routine declared at the unit's top level resolves its free type name to the
# unit's type even when it is called from inside that block (ADR-20766,
# #20766). The block itself, and routines and closures declared in it, still
# see the block's type.

class K { method n { "top" } }
sub g() { K.n }

{
    my class K { method n { "inner" } }
    is g(), 'top', 'a unit-level routine called inside the block sees the unit type';
    is K.n, 'inner', 'the block itself sees its own type';
    sub in-block() { K.n }
    is in-block(), 'inner', 'a routine declared in the block sees the block type';
    my &c = { K.n };
    is c(), 'inner', 'a closure in the block sees the block type';
    my @seen;
    for ^2 { @seen.push: g() }
    is-deeply @seen, ['top', 'top'], 'so does a call from a loop inside the block';
}

is g(), 'top', 'after the block the routine still sees the unit type';

if True {
    my class K { method n { "if" } }
    is g(), 'top', 'an if body is a block of its own';
    is K.n, 'if', 'and sees its own type';
}

role R { method r { "top" } }
sub gr() { R.^name ~ '/' ~ R.r }
{
    my role R { method r { "inner" } }
    is gr(), 'R/top', 'a block role is hidden from a unit-level routine too';
}

# The issue's own shape: a BEGIN in the block calls the unit routine.
my $begin-saw;
{
    my class K { method n { "inner" } }
    BEGIN $begin-saw = g();
}
is $begin-saw, 'top', 'a BEGIN in the block sees the unit type through the routine';
