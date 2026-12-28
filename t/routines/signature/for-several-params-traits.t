use v6;
use Test;

# Each parameter of a loop over several items follows its own trait:
# `is rw`, `is raw` and `\x` write the item, `is copy` its own copy, and a
# plain one nothing.

plan 26;

sub refuses(&code, $what) { dies-ok &code, $what }

{
    my @a = 1 .. 4;
    for @a -> $x is rw, $y is copy { $x += 10; $y++ }
    is @a, (11, 2, 13, 4), 'rw beside copy';
    @a = 1 .. 5;
    for @a -> $x is rw, $y? is copy { $x += 10; $y //= 0; $y++ }
    is @a, (11, 2, 13, 4, 15), 'rw beside an optional copy';
    @a = 1 .. 4;
    for @a[0 .. 3] -> $x is copy, $y is rw { $x++; $y = 0 }
    is @a, (1, 0, 3, 0), 'copy beside rw, over a slice';
}
for (-> $x, $y is rw { $x = 50 }), (-> $x is rw, $y { $y = 50 }) -> &block {
    my @a = 1 .. 4;
    refuses { block(@a[0], @a[1]) }, 'a block refuses to write its plain parameter';
}
{
    my @a = 1 .. 4;
    refuses { for @a -> $x, $y is rw { $x = 50 } }, 'plain before rw';
    refuses { for @a -> $x is rw, $y { $y = 50 } }, 'plain after rw';
    refuses { for @a -> $x is rw, $y = 7 { $y = 50 } }, 'a default after rw';
    refuses { for @a.reverse -> $x, $y is rw { $x = 50 } }, 'over .reverse';
    refuses { for @a.kv -> $k, $v is rw { $k = 50 } }, 'the key of .kv';
    is @a, (1, 2, 3, 4), 'and the array is as it was';
    my ($p, $q) = 1, 2;
    refuses { for $p, $q -> $x, $y is rw { $x = 50 } }, 'over variables';
    is $p, 1, 'which keep their values';
}
{
    my @a = 1 .. 4;
    for @a -> \x, *@r { x = @r.elems }
    is @a, (0, 0, 0, 0), 'a term before a slurpy';
    for @a -> $x is rw, *@r { $x++ }
    is @a, (1, 1, 1, 1), 'rw before a slurpy';
    @a = 1 .. 4;
    my @seen;
    for @a.kv -> \k, *@r { @seen.push(k) }
    is @a, (1, 2, 3, 4), 'a slurpy loop over .kv leaves the array alone';
    is @seen, (0, 1, 1, 2, 2, 3, 3, 4), 'and reads keys and values';
    refuses { for @a.kv -> $x is rw, *@r { } }, 'a key is no container';
    my %h = a => 1;
    refuses { for %h.kv -> $x is rw, *@r { } }, 'nor is a key of a hash';
}
{
    refuses { for 1, 2 -> $x is raw, $y { $x = 5 } }, 'a raw parameter of a value';
    my @a = 1 .. 4;
    refuses { for @a.kv -> $k is raw, $v { $k = 5 } }, 'a raw key';
    for @a.kv -> $k is raw, $v is raw { $v = $k }
    is @a, (0, 1, 2, 3), 'a raw value of .kv';
    my $v = 3;
    for $v, 2 -> $x is raw, $y { $x = $y }
    is $v, 2, 'a raw parameter of a variable';
}
{
    my @a = 1 .. 6;
    for @a.kv -> $i, $v is rw, $j, $w is rw { $v = $i; $w = $j }
    is @a, (0, 1, 2, 3, 4, 5), 'two pairs of .kv';
    my %h = a => 1, b => 2;
    for %h.kv -> $k, $v is rw { $v = $k }
    is-deeply %h, { a => 'a', b => 'b' }, 'a hash';
    my @out;
    for 1 .. 3 -> $x is copy, $y? { @out.push($x++) }
    is @out, (1, 3), 'copies of a range';
}
