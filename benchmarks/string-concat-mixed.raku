# Non-literal `~=` appends: the companion of string-concat.raku, whose loop
# only appends a literal. Real string building appends values: a number, a
# Str held in a variable, a short interpolated piece. This loop does all three
# per iteration, so the row measures the `~=` path for an Int operand, a Str
# variable operand and a freshly built Str operand (ADR-19681 §5, #19681).
# 10,000 iterations (30,000 appends) keep it as cheap as string-concat under
# callgrind; when it was added, mutsu's time grew 4x per doubling of the count.
sub workload() {
    my $s = '';
    my $sep = ',';
    for ^10000 -> $i {
        $s ~= $i;
        $s ~= $sep;
        $s ~= "<$i>";
    }
    "{$s.chars} {$s.substr(*-16)}";
}

# Warm timed section (convention: benchmarks/bench-regex-match.raku, docs/benchmarks.md):
# the workload runs twice untimed and a third time timed, and that third run is printed
# as `bench-section-seconds:`, so scripts/bench-ci.sh records a `@section` series free of
# interpreter startup. Under scripts/bench-det.sh (BENCH_DET=1) it runs once.
my $warm = %*ENV<BENCH_DET> ?? 0 !! 2;
workload() for ^$warm;
my $t0 = now;
my $result = workload();
say "bench-section-seconds: {now - $t0}";
say $result;
