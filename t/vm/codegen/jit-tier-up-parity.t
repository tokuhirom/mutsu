use Test;

# A small routine the JIT compiles because it was called often first compiles
# in the fast tier, then again in the speed tier once it has been called
# MUTSU_JIT_UPGRADE_THRESHOLD times (#19693). The swap happens between two
# calls of the routine, while other calls of it may be on the stack. Every
# program below must print the same with the JIT off, with the tier-up at a
# few calls, and with no tier-up at all (straight to the speed tier).

plan 3;

sub run-all(Str $code) {
    my @out;
    for (('off', '0'), ('on', '5'), ('on', '0')) -> ($jit, $upgrade) {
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
