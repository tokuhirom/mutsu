use Test;

# A counted loop that stores Ints into a captured, thread-shared array runs as
# a loop kernel through the shared in-range store (#18274). Every shape that
# store does not serve must still answer what the interpreter answers.

plan 7;

sub disjoint-writers() {
    my @backing = 0 xx 64;
    my @slots := @backing;
    my @writers;
    for ^4 -> $t {
        @writers.push: start {
            for ^7000 -> $i { @slots[$t * 16 + ($i +& 15)] = $t * 1000 + $i }
            1
        }
    }
    await @writers;
    [+] @slots
}
is disjoint-writers(), 543456, 'disjoint slots written from four threads';

sub read-modify-write() {
    my @a = 1 xx 8;
    my $blk = { for ^8 -> $i { @a[$i] = @a[$i] + 1 }; @a.join(',') };
    $blk()
}
is read-modify-write(), '2,2,2,2,2,2,2,2', 'a store next to a read of the captured array';

sub past-the-end() {
    my @backing = 0 xx 4;
    my @g := @backing;
    my @w = (^2).map: -> $t { start { for ^8 -> $i { @g[$t * 8 + $i] = $i }; 1 } };
    await @w;
    @g.elems ~ ':' ~ @g.join(',')
}
is past-the-end(), '16:0,1,2,3,4,5,6,7,0,1,2,3,4,5,6,7', 'stores past the end grow the array';

sub single-thread() {
    my @a = 0 xx 4;
    my $blk = { for ^20 -> $i { @a[$i +& 3] = $i }; @a.join(',') };
    $blk()
}
is single-thread(), '16,17,18,19', 'a captured array written by one thread';

sub typed-array() {
    my Int @backing = 0 xx 4;
    my @t := @backing;
    my @w = (^2).map: -> $k { start { for ^8 -> $i { @t[$k * 2 + ($i +& 1)] = $i }; 1 } };
    await @w;
    @t.join(',')
}
is typed-array(), '6,7,6,7', 'a typed captured array';

sub str-values() {
    my @backing = 0 xx 4;
    my @s := @backing;
    my @w = (^2).map: -> $k { start { for ^4 -> $i { @s[$k * 2 + ($i +& 1)] = "v$i" }; 1 } };
    await @w;
    @s.join(',')
}
is str-values(), 'v2,v3,v2,v3', 'Str values take the generic path';

sub after-threads() {
    my @backing = 0 xx 8;
    my @x := @backing;
    await (^2).map: -> $k { start { for ^4 -> $i { @x[$k * 4 + $i] = $k } ; 1 } };
    my $blk = { for ^8 -> $i { @x[$i] = $i * 2 }; 1 };
    $blk();
    @x.join(',')
}
is after-threads(), '0,2,4,6,8,10,12,14', 'stores after the threads have finished';
