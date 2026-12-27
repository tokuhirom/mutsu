use Test;

# A small routine the JIT compiles because it was called often first compiles
# in the fast tier, then again in the speed tier once it has been called
# MUTSU_JIT_UPGRADE_THRESHOLD times (#19693). The swap happens between two
# calls of the routine, while other calls of it may be on the stack. Every
# program below must print the same with the JIT off, with the tier-up at a
# few calls, and with no tier-up at all (straight to the speed tier). The body
# of a loop does the same, counting its iterations (#19631); a loop that runs
# natively as a whole must stop for the swap and go on at the right item.

plan 10;

sub run-all(Str $code, Str $few = '5') {
    my @out;
    for (('off', '0'), ('on', $few), ('on', '0')) -> ($jit, $upgrade) {
        my %env = %*ENV;
        %env<MUTSU_JIT> = $jit;
        %env<MUTSU_JIT_THRESHOLD> = '2';
        %env<MUTSU_JIT_UPGRADE_THRESHOLD> = $upgrade;
        my $proc = run($*EXECUTABLE, '-e', $code, :%env, :out, :err);
        @out.push: $proc.out.slurp(:close) ~ $proc.err.slurp(:close);
    }
    @out
}

my @plain = run-all(q:to/CODE/);
    sub rotl(uint32 $n, $b) { $n +< $b +| $n +> (32 - $b) }
    my $s = 0;
    $s = ($s + rotl($_, $_ % 31)) mod 2**32 for ^200;
    say $s;
    CODE
is-deeply @plain.unique.elems, 1, 'a small routine gives the same result in every tier'
    or diag @plain.raku;

my @recursive = run-all(q:to/CODE/);
    sub fib($n) { $n < 2 ?? $n !! fib($n - 1) + fib($n - 2) }
    say fib(15);
    CODE
is-deeply @recursive, ["610\n" xx 3], 'a recursive routine moves up while its own calls are live';

my @closure = run-all(q:to/CODE/);
    my @f = * + * * *, { $^a ~ $^b ~ $^c };
    my $A = (10, 2, 3, 4);
    my @r;
    @r.push: @f[$_ % 2](|$A[1..3]) for ^40;
    say @r.join(',');
    CODE
is-deeply @closure.unique.elems, 1, 'closures called through slips give the same result in every tier'
    or diag @closure.raku;

sub same-in-every-tier(Str $code, Str $expected, Str $what) {
    # A loop moves up at a tenth of the calls a routine does.
    is-deeply run-all($code, '50'), [$expected xx 3], $what;
}

same-in-every-tier q:to/CODE/, "465 a29\n", 'a loop over a range moves up while it runs';
    my $s = 0;
    my $t = '';
    for 1..30 -> $i { $s += $i; $t = 'a' ~ ($i - 1) }
    say "$s $t";
    CODE

same-in-every-tier q:to/CODE/, "30: 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29\n", 'every item of the range is seen exactly once';
    my @seen;
    for ^30 -> $i { @seen.push($i) }
    say @seen.elems, ': ', @seen.join(' ');
    CODE

same-in-every-tier q:to/CODE/, "4 3,5,6,7\n4 3,5,6,7\n4 3,5,6,7\n4 3,5,6,7\n", 'a loop with next and last, run again and again';
    sub f() {
        my @r;
        for 1..20 -> $i { next if $i < 3 || $i == 4; last if $i == 8; @r.push($i) }
        @r.elems ~ ' ' ~ @r.join(',')
    }
    say f() for ^4;
    CODE

same-in-every-tier q:to/CODE/, "0,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19\n", 'a while loop';
    my @r;
    my $n = 0;
    while $n < 20 { @r.push($n); $n++ }
    say @r.join(',');
    CODE

same-in-every-tier q:to/CODE/, "19,17,15,13,11,9,7,5,3,1 -1\n", 'a C-style loop runs its step after every body';
    my @r;
    my $i;
    loop ($i = 19; $i > 0; $i -= 2) { @r.push($i) }
    say @r.join(','), ' ', $i;
    CODE

same-in-every-tier q:to/CODE/, "12 78 died at 12\n", 'an error leaves the loop at its own item';
    my $at;
    my $s = 0;
    try {
        for 1..40 -> $i { $at = $i; $s += $i; die "died at $i" if $i == 12 }
    }
    say "$at $s $!.message()";
    CODE

same-in-every-tier q:to/CODE/, "0,1,4,9,16,25,36,49,64,81,100,121,144,169,196\n", 'a gather suspended inside a loop';
    my $l := gather for ^50 -> $i { take $i * $i };
    say $l[^15].join(',');
    CODE
