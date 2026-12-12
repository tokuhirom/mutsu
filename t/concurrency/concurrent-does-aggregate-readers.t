use Test;

# A role `does` put on an Array/Hash node before `start` is seen by every
# worker, and concurrent readers of a composed aggregate keep working
# (ADR-20967 §3.4, slice 4). No assertion is made on an unsynchronized race.

plan 6;

role Q { has $.n is rw = 3; method q { 42 } }

my @a = 1..10;
my $holder = @a;
@a does Q;

my @names = await (^4).map: { start { $holder.^name } };
is-deeply @names, ['Array+{Q}' xx 4], 'workers see the role through another holder';

my @calls = await (^4).map: { start { $holder.q + $holder.n } };
is-deeply @calls, [45 xx 4], 'workers call the role method and read its attribute';

my @sums = await (^4).map: -> $w {
    start {
        my $total = 0;
        for ^200 { $total += $holder.elems + ($holder ~~ Q ?? 1 !! 0) }
        $total
    }
};
is-deeply @sums, [2200 xx 4], 'concurrent readers of a composed array keep working';

my %h = a => 1, b => 2;
my $hholder = %h;
%h does Q;
my @hnames = await (^4).map: { start { $hholder.^name ~ $hholder.q } };
is-deeply @hnames, ['Hash+{Q}42' xx 4], 'workers see a hash composition';

# A composition made on a worker is seen by the main thread once it joined.
my @b = 1, 2;
my $bholder = @b;
await start { @b does Q };
is $bholder.^name, 'Array+{Q}', 'a does on a worker is seen after the join';
is $bholder.q, 42, 'and its role method dispatches';
