use Test;

# `callframe(N).line` is the line frame N is at, also when frame N's call to
# frame N-1 was inlined by the TRIR tier: the inlined callee's routine-stack
# entry records the call site's line (#22111).

plan 4;

sub line-of(Int $n) { (callframe($n).line, callframe($n).code.name) }
sub ln1($a) {
    line-of($a)
}
sub ln2($a) {
    ln1($a)
}

is ln2(1).join(' '), '11 ln1', 'frame 1';
is ln2(2).join(' '), '14 ln2', 'frame 2, whose call to frame 1 was inlined';
is ln2(3).join(' '), '19 <unit>', 'frame 3';

# Hot enough to stay on the fast tiers.
my @lines = (^50).map({ +ln2(2)[0] });
is @lines.unique.join(','), '14', 'the same line on every call';
