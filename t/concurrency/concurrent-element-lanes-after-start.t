use v6;
use Test;

# ADR-23783 D3/D4: once a thread has been started, element stores, pushes,
# deletes and reads take the container's guard instead of the general path.
# They must answer what they answer before any `start`, and lose nothing when
# several threads reach one container.

plan 26;

sub stores($n)      { my @a = 0 xx 16; for ^$n -> $i { @a[$i % 16] = $i }; @a.sum }
sub bound($n)       { my @b = 0 xx 16; my @a := @b; for ^$n -> $i { @a[$i % 16] = $i }; "{@a.sum} {@b.sum}" }
sub captured($n)    { my @a = 0 xx 16; my &g = { @a[0] = -1 }; for ^$n -> $i { @a[$i % 16] = $i }; g(); @a.sum }
sub grows($n)       { my @a; for ^$n -> $i { @a[$i] = $i }; "{@a.elems} {@a.sum}" }
sub pushes($n)      { my @a; for ^$n -> $i { @a.push($i) }; "{@a.elems} {@a.sum}" }
sub strings($n)     { my @a = 'x' xx 4; for ^$n -> $i { @a[$i % 4] = "s$i" }; @a.join(',') }
sub reads($n)       { my @a = ^16; my $s = 0; for ^$n -> $i { $s += @a[$i % 16] }; $s }
sub grid($n)        { my @g = [1, 2], [3, 4]; my $s = 0; for ^$n -> $i { $s += @g[$i % 2][1] }; $s }
sub hash($n)        { my %h; for ^$n -> $i { %h{$i % 16} = $i }; "{%h.elems} {%h.values.sum}" }
sub hash-steps($n)  { my %h; for ^$n -> $i { %h{$i % 7}++ }; %h.sort.map(*.value).join(',') }
sub hash-delete($n) { my %h = (^$n).map({ $_ => 1 }); for ^$n -> $i { %h{$i}:delete if $i % 3 }; %h.elems }
sub two-arrays($n)  { my @a = 0 xx 8; my @b = ^8; for ^$n -> $i { @a[$i % 8] = @b[($i + 1) % 8] }; @a.join(',') }

my @cases = :&stores, :&bound, :&captured, :&grows, :&pushes, :&strings, :&reads, :&grid,
    :&hash, :&hash-steps, :&hash-delete, :&two-arrays;
my %before = @cases.map({ .key => .value.(5000) });
await start { 1 };
is .value.(5000), %before{.key}, "{.key} answers the same after a start" for @cases;

# Four writers of one array, each in its own slots.
{
    my @backing = 0 xx 64;
    my @slots := @backing;
    await (^4).map: -> $t { start { for ^20_000 -> $i { @slots[$t * 16 + ($i +& 15)] = $t * 100_000 + $i }; 1 } };
    is-deeply @backing.List, (^4).map(-> $t { |(19_984 ..^ 20_000).map($t * 100_000 + *) }).List,
        'four writers of one array lose no store';
}

# One writer in range while another thread makes the array grow.
{
    my @backing = 0 xx 16;
    my @shared := @backing;
    await
        start { for ^30_000 -> $i { @shared[$i +& 15] = $i }; 1 },
        start { for ^30_000 -> $i { @shared.push($i) }; 1 };
    is @backing.elems, 30_016, 'every push landed';
    is @backing[^16].sum, (29_984 ..^ 30_000).sum, 'every in-range store landed';
    is @backing[16..*].sum, (^30_000).sum, 'the pushed values are whole';
}

# Two threads pushing to one array, and four storing to one hash: rakudo loses
# pushes and may crash here; mutsu keeps every one (ADR-0068).
{
    my @shared;
    await (^2).map: -> $t { start { for ^20_000 -> $i { @shared.push($i) }; 1 } };
    is @shared.elems, 40_000, 'two pushing threads lose nothing';
}

# Four threads storing to one hash, each under its own keys.
{
    my %shared;
    await (^4).map: -> $t { start { for ^2_000 -> $i { %shared{$t * 10_000 + $i} = $i }; 1 } };
    is %shared.elems, 8_000, 'four threads storing to one hash lose no key';
    is %shared.values.sum, 4 * (^2_000).sum, '... and no value';
}

# A captured scalar another thread writes is read on every iteration.
{
    my $go = 0;
    my @a = 0 xx 16;
    my $waiter = start {
        my $seen = 0;
        loop { for ^500 -> $i { @a[$i +& 15] = $go; $seen = $go }; last if $seen == 7 }
        $seen;
    };
    $go = 7;
    is await($waiter), 7, 'a loop that stores sees a scalar another thread writes';
}

# A displaced object's DESTROY may use the very container it left.
{
    my @log;
    my @a = 0 xx 4;
    my $n = 0;
    class Noisy { has $.i; submethod DESTROY { $n = $n + @a.elems } }
    for ^400 -> $i { @a[$i % 4] = Noisy.new(:$i) }
    @a[$_] = 0 for ^4;
    is @a.join(','), '0,0,0,0', 'objects displaced from an array leave it usable';
    my %h;
    for ^400 -> $i { %h{$i % 4} = Noisy.new(:$i) }
    %h{$_} = 0 for ^4;
    is %h.values.sum, 0, '... and from a hash';
}

# Shapes the lanes leave to the general path still answer.
{
    my Int @typed = 1, 2, 3;
    dies-ok { for ^3 -> $i { @typed[$i] = 'no' } }, 'a typed array still checks its element';
    my @d is default(42) = 1, 2, 3;
    for ^3 -> $i { @d[$i] = Nil }
    is @d.join(','), '42,42,42', 'Nil still resets to the default';
    my @source = 1, 2, 3;
    my @other = 7, 8, 9;
    my @alias := @source;
    for ^3 -> $i { @alias[$i] = 0; @alias := @other if $i == 0 }
    is "{@source} | {@other}", '0 2 3 | 7 0 0', 'a rebind inside the loop is followed';
    my @sparse;
    for ^3 -> $i { @sparse[$i * 2] = $i }
    is @sparse.elems, 5, 'a store past the end still leaves holes';
}
