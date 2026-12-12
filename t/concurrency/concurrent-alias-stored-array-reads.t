use Test;

# A container filled through a `:=` alias before any second thread exists is
# read by worker threads: every read sees the stored values, and a later store
# (once the workers exist) is seen too (#20098: such a cell used to stay on the
# locked read path for good; it now publishes like any other).

plan 4;

my @a = 0 xx 64;
my $ar := @a;
$ar[$_] = $_ * 2 for ^64;

my %h;
my $hr := %h;
$hr{"k$_"} = $_ * 3 for ^64;

my @array-sums = await (^4).map: -> $w {
    start {
        my $s = 0;
        $s += @a[$_ % 64] for ^2048;
        $s
    }
};
my @hash-sums = await (^4).map: -> $w {
    start {
        my $s = 0;
        $s += %h{"k{$_ % 64}"} for ^2048;
        $s
    }
};
# Each worker reads every element 2048 / 64 = 32 times.
my $array-sum = 32 * ([+] (^64).map(* * 2));
my $hash-sum = 32 * ([+] (^64).map(* * 3));
is-deeply @array-sums, [$array-sum xx 4], 'every worker reads the alias-stored array';
is-deeply @hash-sums, [$hash-sum xx 4], 'every worker reads the alias-stored hash';

# A store made after the workers ran is visible to the next readers.
$ar[5] = 1000;
$hr<k5> = 2000;
is-deeply (await (^4).map: { start { @a[5] } }), (1000 xx 4).List,
    'a later array store is read by new workers';
is-deeply (await (^4).map: { start { %h<k5> } }), (2000 xx 4).List,
    'a later hash store is read by new workers';
