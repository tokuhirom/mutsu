use Test;

# A frame that runs on the TRIR tier and inlined its call reports the line
# it called from, not the line it was itself called from (#22111). The
# inlined callee's routine-stack entry used to take the caller's stale line.

plan 4;

sub line-of(Int $n) { callframe($n).line }
sub ln1($a) {
    line-of(2)
}
sub ln2($a) {
    ln1($a)
}
is ln2(1), 14, 'callframe(2).line of a TRIR frame is its call site';

sub lines() { callframe(1).line ~ ' ' ~ callframe(2).line ~ ' ' ~ callframe(3).line }
sub k1($a) {
    lines()
}
sub k2($a) {
    k1($a)
}
is k2(1), '20 23 25', 'every frame reports its own line';

sub inner($a) {
    my $x = $a + 1;
    $x
}
sub outer($a) {
    my $y = inner($a);
    die "boom" if $y > 1;
    $y
}
my $e = (try { outer(5) }) // $!;
is $e.backtrace.list.first({ .subname eq 'outer' }).line, 33, 'the caller is at its own line again after the inlined call';
is ln2(2), 14, 'and again on a second call';
