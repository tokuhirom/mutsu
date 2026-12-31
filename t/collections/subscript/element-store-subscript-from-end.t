use Test;

plan 24;

# `@a[*-1][0] = v` and its kin: a subscript counted from the end in a store
# through two levels.

{
    my @a = [1, 2], [3, 4];
    @a[*-1][0] = 'x';
    is-deeply @a, [[1, 2], ['x', 4]], 'the last row';
    @a[*-2][*-1] = 'y';
    is-deeply @a, [[1, 'y'], ['x', 4]], 'both subscripts';
    @a[0][*-2] = 'z';
    is-deeply @a, [['z', 'y'], ['x', 4]], 'the second alone';
    @a[*-1][0] ~= '!';
    is @a[1][0], 'x!', 'with an operator';
    @a[*-1][3] = 'far';
    is @a[1].elems, 4, 'a store past the end of the row';
    @a[*-1]<0> = 'k' if False;
    dies-ok { @a[*-3][0] = 1 }, 'before the first row';
    dies-ok { @a[0][*-9] = 1 }, 'before the first element';
    is @a.elems, 2, 'which add no row';
}
{
    my @h = {a => 1}, {a => 2};
    @h[*-1]<a> = 5;
    is @h[1]<a> ~ @h[0]<a>, '51', 'rows that are hashes';
    my %h = k => [1, 2, 3];
    %h<k>[*-1] = 9;
    is %h<k>.join(','), '1,2,9', 'a hash of arrays';
}
{
    my @a = [1, 2], [3, 4];
    my $n = 2;
    @a[* - $n][0] = 'v';
    is @a[0][0], 'v', 'an offset held in a variable';
    @a[*div 2][0] = 'half';
    is @a[1][0], 'half', 'another computation';
    @a[{ $_ - 1 }][1] = 'block';
    is @a[1][1], 'block', 'a block';
    @a[*-1, *-2][0] = 'l', 'm' if False;
}
{
    my @a = [1, 2], [3, 4];
    my sub set($v) { @a[*-1][0] = $v }
    set(7);
    is @a[1][0], 7, 'an array of the enclosing routine';
    my @b := @a;
    @b[*-1][1] = 8;
    is @a[1][1], 8, 'through an alias';
}
my @file = [1, 2], [3, 4];
sub set-file($v) { @file[*-1][*-1] = $v }
set-file(6);
is @file[1][1], 6, 'an array of the file';
{
    my Int @t = 1, 2;
    my @a = 0, @t;
    dies-ok { @a[*-1][0] = 'no' }, 'a typed row checks its elements';
    is @t[0], 1, 'and keeps them';
    my @e;
    dies-ok { @e[*-1][0] = 1 }, 'an empty array has no last row';
}
{
    my @a = [1, 2], 1..4, (1, 2), (1, 2).Seq;
    for 'a Range' => 1, 'a List' => 2, 'a Seq' => 3 {
        throws-like { @a[.value][*-1] = 9 }, X::Assignment::RO, "{.key} as the row is not written";
    }
    throws-like { @a[1][*-9] = 9 }, X::Assignment::RO, 'nor before the start of a Range';
    throws-like { @a[2][*-9] = 9 }, X::Assignment::RO, 'or of a List';
}
