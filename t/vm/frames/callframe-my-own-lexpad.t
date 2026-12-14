use Test;

# `callframe(N).my` is frame N's own lexpad: an outer scope's lexical is not
# visible through an inner frame's `.my`, and the frame that declares one sees
# it. `callframe(N).line` is the line frame N is at (#21699).

plan 10;

my $top = 'top';
my &kt = { $top };

sub a2($x) {
    (callframe(1).code.name, callframe(2).code.name,
     callframe(1).my<$top>, callframe(2).my<$top>)
}
sub a1($x) { a2($x) }
is-deeply a1(1), ('a1', '<unit>', Any, 'top'), 'callframe(N).my reads frame N';

sub peek(Int $n) { (callframe($n).code.name, callframe($n).my<$top>) }
sub p2($x) { (peek(1), peek(2), peek(3)) }
sub p1($x) { p2($x) }
is-deeply p1(1), (('p2', Any), ('p1', Any), ('<unit>', 'top')),
    'a frame further out, through a routine taking the depth';

sub b2() { callframe(1).my.keys.grep(/^<[$@%&]> <[a..z]>/).sort.List }
sub b1($y) { my $in-b1 = 1; b2() }
is-deeply b1(1), ('$in-b1', '$y'), 'an inner frame lists only its own lexicals';
ok callframe(0).my<$top>:exists, 'the declaring frame lists its lexical';

sub c2() { (callframe(1).my<$loc>, callframe(1).my<$z>) }
sub c1($z) { my $loc = 'c1-local'; my &keep = { $loc, $z }; c2() }
is-deeply c1(5), ('c1-local', 5), 'a caller frame reads its own locals and parameters';

sub line-of(Int $n) { callframe($n).line }
sub ln1($a) {
    line-of(2)
}
sub ln2($a) {
    ln1($a)    # the line callframe(2) reports
}
is ln2(1), 39, 'callframe(2).line is the line frame 2 is at';

sub deep3() { callframe(2).my<$d1> }
sub deep2() { deep3() }
sub deep1() { my $d1 = 'one'; my &keep = { $d1 }; deep2() }
is deep1(), 'one', 'two frames out';

sub loop-reader() { callframe(1).my<$i> }
sub looper() { my @seen; for ^3 -> $i { @seen.push: loop-reader() }; @seen }
is-deeply looper(), [Any, Any, Any], 'a for block is a frame of its own';

sub rec($n) { my &keep = { $n }; $n == 0 ?? callframe(2).my<$n> !! rec($n - 1) }
is rec(3), 2, 'a recursive frame reads its own parameter';

sub sum-to($n) { my $s = 0; $s += $_ for 1..$n; $s }
is sum-to(100), 5050, 'ordinary routines still compute the same';
