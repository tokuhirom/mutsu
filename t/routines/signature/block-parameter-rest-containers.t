use Test;

# The slurpy part of a block's sub-signature: `for`, `given` and `if` unpack it
# as a routine does.

plan 8;

{
    sub flat(|) { die 'the program\'s own flat' }
    my @seen;
    for ([1, 2, 3],) -> [$a, *@r] { @seen.push: @r.join('-') }
    given [4, 5, 6] -> [$a, *@r] { @seen.push: @r.join('-') }
    is-deeply @seen, ['2-3', '5-6'], 'a sub flat of the program is not called';
}

my @l = [1, 2, 3], [4, 5, 6];
for @l -> [$a, *@r is raw] { @r[0]++ }
is-deeply @l, [[1, 3, 3], [4, 6, 6]], 'for: *@r is raw holds the elements\' containers';
given @l[0] -> [$a, *@r is raw] { @r[1] = 9 }
is-deeply @l[0], [1, 3, 9], 'given';
if @l[1] -> [$a, *@r is raw] { @r[1] = 8 }
is-deeply @l[1], [4, 6, 8], 'if';
for @l -> [$a, *@r] { @r[0]++ }
is-deeply @l, [[1, 3, 9], [4, 6, 8]], 'without the trait they are copies';

my @a = 1, 2, 3;
my @r := @a[1, 2].flat.list;
@r[0]++;
is-deeply @a, [1, 3, 3], 'SLICE.flat.list';
my @s := flat(@a[1 .. *]).list;
@s[1]++;
is-deeply @a, [1, 3, 4], 'flat(SLICE).list';
my @n := @a[(0, 1), 2].flat.list;
is @n.elems, 3, 'the lists in a slice are taken apart';
