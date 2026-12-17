# `$s ~= $sep` next to an Int append and an interpolated append, the
# string-concat-mixed loop: `$sep` is an append source (ADR-19681), so the
# loop runs as one kernel. The caller reads the `MUTSU_VM_STATS` line.
sub work() {
    my $s = '';
    my $sep = ',';
    for ^4000 -> $i {
        $s ~= $i;
        $s ~= $sep;
        $s ~= "<$i>";
    }
    "{$s.chars} {$s.substr(*-16)}";
}
say work();
