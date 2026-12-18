use Test;

# rakudo's `Supplier.Supply` is serial: emits from several threads run a
# `.tap` callback one at a time, as with `.act` (Mux's demux tap, #22685).

plan 2;

my $s = Supplier.new;
my $lock = Lock.new;
my $in = 0;
my $max = 0;
my @seen;
$s.Supply.tap: -> $v {
    $lock.protect: { $in++; $max = $in if $in > $max };
    sleep 0.02;
    @seen.push: $v;
    $lock.protect: { $in-- };
};
await (^4).map: -> $t { start { $s.emit($t * 10 + $_) for ^3 } };

is $max, 1, 'tap callbacks never overlap';
is @seen.elems, 12, 'every emit reached the tap';
