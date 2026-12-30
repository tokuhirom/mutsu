use Test;

plan 2;

# Threads that read an attribute while others store it: a read must not take
# the lock of the attributes twice, or a store that waits between the two stops
# them all.

class Cell {
    has $!v;
    has $!n = 0;
    has $!w;
    method set($x) { $!v = $x; $!n = $!n + 1; $!v }
    method get     { $!v }
    method bind    { $!w := 5 }
}

my $cell = Cell.new;
$cell.set(0);
# An attribute bound to a value makes a store look for one.
$cell.bind;
my @workers = (^8).map: -> $w {
    start {
        for ^400 { $w %% 2 ?? $cell.set($_) !! $cell.get }
        1
    }
};
my $all = Promise.allof(@workers);
await Promise.anyof($all, Promise.in(60));
ok $all.so, 'all of them end';
is ($all.so ?? @workers.map(*.result).sum !! 0), 8, 'with their answers';
