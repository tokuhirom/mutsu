use v6;
use Test;

# A list of indices into a one-dimensional shaped array is a slice, also when
# it holds one index: the value is assigned as a list, not stored whole
# (Net::IP::Parse fills its address bytes this way, #24422).

plan 11;

{
    my @b[4];
    my @i = 0,;
    @b[@i] = (5,);
    is-deeply @b[0], 5, 'an Array of one index takes the first value of the list';
}
{
    my @b[4];
    @b[(2,)] = 5, 6;
    is-deeply @b[2], 5, 'a List of one index drops the values left over';
}
{
    my @b[4];
    my @i = 1,;
    @b[@i] = 7;
    is-deeply @b[1], 7, 'a value that is no list is stored as it is';
}
{
    my int @b[4];
    my @i = 1,;
    @b[@i] = (5,);
    is-deeply @b[1], 5, 'a native shaped array takes it too';
}
{
    my @b[4];
    my $i = 0;
    (@b[$i++], @b[$i++]) = (1, 2);
    is-deeply @b[^2], (1, 2), 'elements with `$i++` as targets of a list assignment';
    is $i, 2, '... each index expression runs once';
}
{
    my @b[4];
    my $i = 3;
    (@b[$i--], @b[$i--]) = (1, 2);
    is-deeply @b[2, 3], (2, 1), '... and with `$i--`';
}
{
    my subset U8 of UInt where * < 256;
    my sub bytes($w) { Array[U8].new($w +> 8, $w +& 0xff) }
    my U8 @b[4];
    my $i = 0;
    for 0x0102, 0x0304 -> $w { (@b[$i++], @b[$i++]) = bytes $w }
    is-deeply @b[^4], (1, 2, 3, 4), 'values from a call that returns an Array';
}
{
    my UInt @b[2];
    my @i = 1,;
    throws-like { @b[@i] = "x", }, X::TypeCheck, 'the element type is checked';
}
{
    my @b[4];
    my @i = 1,;
    is-deeply (@b[@i] = (5, 6)), (5,), 'the assignment returns what it stored';
    @b[@i] := (9,);
    is-deeply @b[1], 9, 'a bind takes the first value as well';
}
