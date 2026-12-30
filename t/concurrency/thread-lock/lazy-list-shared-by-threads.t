use Test;

# https://github.com/tokuhirom/mutsu/issues/25710
# Threads that iterate one lazy list see the same elements, whichever of them
# produces them.

plan 13;

sub in-threads(&code, :$threads = 6) {
    (await (^$threads).map: { start code() }).unique.List
}

sub sum-of-first(@a, $count) {
    my $n = 0;
    my $sum = 0;
    for @a { last if $n == $count; $sum += $_; $n++ }
    "$n/$sum"
}

is-deeply in-threads({ 1 }), (1,), 'the helper answers one value for equal answers';

for ^3 {
    my @map = (1..Inf).map({ $_ });
    my @gather = lazy gather { for 1..Inf { take $_ } };
    my @sequence = 1, * + 1 ... *;
    my %seen;
    %seen{in-threads({ sum-of-first(@map, 200) }).join('|')}++;
    %seen{in-threads({ sum-of-first(@gather, 200) }).join('|')}++;
    %seen{in-threads({ sum-of-first(@sequence, 200) }).join('|')}++;
    is-deeply %seen, %('200/20100' => 3), 'for loops over a shared map, gather and sequence';
}

{
    my @odd = (1..Inf).grep(* % 2);
    is-deeply in-threads({ my $s = 0; for @odd { last if $_ > 200; $s += $_ }; $s }), (10000,),
        'a shared grep';
}

{
    my @map = (1..Inf).map({ $_ });
    is-deeply in-threads({ my $s = 0; $s += @map[$_] for ^200; $s }), (20100,),
        'subscripts of a shared list';
}

{
    my @fib = 1, 1, * + * ... *;
    is-deeply in-threads({ @fib[60] }), (2504730781961,), 'a sequence that reads its last elements';
    my @clone = @fib.clone;
    is-deeply in-threads({ @clone[70] }), (308061521170129,), 'a clone of it';
}

{
    my $seq = (gather { for 1..200 { take $_ } }).cache;
    is-deeply in-threads({ my $s = 0; $s += $_ for $seq.list; $s }), (20100,), 'a cached gather';
}

{
    my atomicint $calls = 0;
    my @map = (1..Inf).map({ $calls⚛++; $_ });
    in-threads({ sum-of-first(@map, 100) });
    ok $calls <= 101, 'the block runs once per element';
}

{
    # The block of the producing thread wants the lock that the other thread
    # holds while it waits for an element.
    my $lock = Lock.new;
    my $locked = Promise.new;
    my $waiting = Promise.new;
    my @map = (1..Inf).map({
        if $_ == 2 && $waiting.status == Planned { $waiting.keep; await $locked }
        $lock.protect({ $_ })
    });
    my $producer = start { sum-of-first(@map, 5) };
    my $holder = start {
        await $waiting;
        $lock.protect({ $locked.keep; sum-of-first(@map, 5) })
    };
    is-deeply (await $producer, $holder), ('5/15', '5/15'), 'a blocked producer is overtaken';
}

{
    my @map = (1..Inf).map({ die 'no' if $_ == 5; $_ });
    is-deeply in-threads({ my $s = 0; try { for @map { $s += $_ } }; $s }), (10,),
        'a block that dies lets the other threads go on';
}

{
    my @source = lazy gather { for 1..Inf { take $_ } };
    my @lists = (^4).map: -> $i { my @l = @source.map({ $_ + $i }); $%( :@l ) };
    my @sums = await (^8).map: -> $t { start { sum-of-first(@lists[$t % 4]<l>, 100) } };
    is @sums.join(' '), (<100/5050 100/5150 100/5250 100/5350> xx 2).flat.join(' '),
        'lists that read one shared source';
}
