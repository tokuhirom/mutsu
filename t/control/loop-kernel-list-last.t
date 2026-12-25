# `last` ends a `for` over a list that went back into its loop kernel after a
# bail, not only the stretch of items the kernel was given; so do the other ways
# out of an iteration. The shapes live in t/fixtures/kernel-list-last.raku.
use Test;

my $fixture = $?FILE.IO.parent(2).add('fixtures/kernel-list-last.raku').Str;

# What rakudo prints.
my $expected = q:to/END/;
    last at 6: 7 7 7 7 8 7 2001 21 7
    last at 50: 51 51 51 51 52 51 2001 153 7
    last at 69: 70 70 70 70 71 70 2001 210 7
    last at 70: 71 71 71 71 72 71 2001 213 7
    last at 71: 72 72 72 72 73 72 2001 216 7
    last at 100: 101 101 101 101 102 101 2001 303 7
    last at 300: 301 301 301 301 302 301 2001 903 7
    last at 1000: 1001 1001 1001 1001 1002 1001 2001 3003 7
    last at 9999: 10000 10000 10000 10000 10001 2000 2000 30000 7
    last at 19999: 20000 20000 20000 20000 20001 2000 2000 60000 7
    out at 6: 7 4 20002 7 21 7 7 6 6 9
    out at 70: 71 47 20002 71 213 71 71 70 70 9
    out at 100: 101 67 20002 101 303 101 101 100 100 9
    out at 1000: 1001 667 20002 1001 3003 1001 1001 1000 1000 9
    out at 19999: 20000 13333 20002 20000 60000 20000 20000 19999 19999 9
    END

for ({}, 'with kernels on'), ({ MUTSU_KERNEL => 'off' }, 'with kernels off'),
    ({ MUTSU_JIT => 'off' }, 'in the interpreter') -> (%extra-env, $how) {
    my %env = |%*ENV, |%extra-env;
    is run($*EXECUTABLE, $fixture, :out, :%env).out.slurp(:close), $expected, "each loop ends where it should $how";
}

done-testing;
