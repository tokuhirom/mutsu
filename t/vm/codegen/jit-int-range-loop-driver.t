use Test;

# An int-range `for` loop whose parameter lives only in its slot runs its hot
# body as a native driver body (#19537): the loop advances natively instead
# of returning to the driver each iteration. Every way out of an iteration
# must behave exactly as on the per-iteration path. The loops run well past
# the JIT threshold (100), so the driver body is in use for most iterations;
# each loop sits in a sub of its own and uses its parameter only as a value,
# which is what lets the parameter live only in its slot.

plan 14;

class Box { has $.v; method get() { $!v } }

sub plain-sum($n) {
    my $s = 0;
    for 1..$n -> $i { my $b = Box.new(v => 1); $s += $b.get * $i }
    $s
}
is plain-sum(1000), 500500, 'a hot body runs every item once';
is plain-sum(1000), 500500, 'and again on a later call';

sub exclusive-sum($n) {
    my $s = 0;
    for 0..^$n -> $i { my $b = Box.new(v => 1); $s += $b.get * $i }
    $s
}
is exclusive-sum(1000), 499500, 'an exclusive range stops before its end';

sub odd-sum($n) {
    my $s = 0;
    for 1..$n -> $i { next if $i %% 2; my $b = Box.new(v => 1); $s += $b.get * $i }
    $s
}
is odd-sum(1000), 250000, '`next` continues with the following item';

sub sum-to-six-hundred($n) {
    my $s = 0;
    for 1..$n -> $i { last if $i > 600; my $b = Box.new(v => 1); $s += $b.get * $i }
    $s
}
is sum-to-six-hundred(1000), 180300, '`last` ends the loop at its item';

sub redo-once($n) {
    my $s = 0;
    my $redone = 0;
    for 1..$n -> $i {
        my $b = Box.new(v => 1);
        $s += $b.get * $i;
        if $i == 500 && !$redone { $redone = 1; redo }
    }
    $s
}
is redo-once(1000), 500500 + 500, '`redo` reruns the current item';

# The failures come from callees: a body that names `die`, `take`, `warn`,
# `redo` or `return` itself keeps its parameter bound by name, so it never
# runs as a driver body.
sub stop-at($k) { die "stop at $k" if $k == 700 }
sub die-midway($n) {
    my $seen = 0;
    try {
        for 1..$n -> $i { my $b = Box.new(v => 1); $seen = $b.get * $i; stop-at($seen) }
    }
    ($seen, $!.message)
}
my ($seen, $message) = die-midway(1000);
is $seen, 700, 'an exception leaves the loop at its item';
like $message, /'stop at 700'/, 'and propagates';

sub find-first($n) {
    for 1..$n -> $i { my $b = Box.new(v => 1); return $b.get * $i if $i == 333 }
    -1
}
is find-first(1000), 333, '`return` leaves the loop and the routine';

sub closures($n) {
    my @closures;
    for 1..$n -> $i { my $b = Box.new(v => $i * 10); @closures.push({ $b.get }) }
    @closures
}
is closures(300)[250](), 2510, 'a closure keeps its own iteration';

sub nested($n) {
    my $total = 0;
    for 1..$n -> $i { for 1..$n -> $j { my $b = Box.new(v => 1); $total += $b.get * $j } }
    $total
}
is nested(200), 200 * 20100, 'nested loops each run their own range';

sub take-hundreds($k) { take $k if $k %% 100 }
sub hundreds($n) {
    gather { for 1..$n -> $i { my $b = Box.new(v => 1); take-hundreds($b.get * $i) } }
}
is hundreds(1000).elems, 10, 'a gather over the loop sees every take';

sub top-end() {
    my $s = 0;
    my $hi = 9223372036854775807;
    for ($hi - 499)..$hi -> $i { my $b = Box.new(v => 1); $s += $b.get if $i > 0 }
    $s
}
is top-end(), 500, 'an inclusive range ending at the largest Int stops there';

sub warn-at($k) { warn "w" if $k == 250 }
sub warn-once($n) {
    my $s = 0;
    CONTROL { when CX::Warn { .resume } }
    for 1..$n -> $i { my $b = Box.new(v => 1); warn-at($b.get * $i); $s += $b.get * $i }
    $s
}
is warn-once(300), 45150, 'a resumed warning continues the iteration';
