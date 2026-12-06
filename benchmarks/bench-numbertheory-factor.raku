# Factorization with the real Math::NumberTheory 0.1.4 upstream module (#20335).
# The exact 10**45+3 input is the issue's close condition. It takes several
# seconds on each engine, outside the usual 0.1-0.4s benchmark range, because
# a smaller input does not exercise the same long BigInt/Pollard-rho loop.
# BENCH_DET uses a smaller composite to keep callgrind's cost bounded.
# The timed section follows two untimed warm calls and excludes module loading.
use lib $?FILE.IO.parent.add('fixtures/Math-NumberTheory/lib').Str;
use Math::NumberTheory;

my $det = so %*ENV<BENCH_DET>;
my $number = $det ?? 202758977 * 2039334898823 !! 10 ** 45 + 3;
my $expected = $det
    ?? '[(202758977 1) (2039334898823 1)]'
    !! '[(2621 1) (26190869 1) (202758977 1) (2039334898823 1) (35230144787557 1)]';

sub workload() { factor-integer($number).gist }

my $warm = $det ?? 0 !! 2;
workload() for ^$warm;
my $start = now;
my $result = workload();
say "bench-section-seconds: {now - $start}";
die "unexpected factorization: $result" unless $result eq $expected;
say $result;
