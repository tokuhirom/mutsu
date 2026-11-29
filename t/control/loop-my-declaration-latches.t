use Test;

# A `my` declaration whose slot is its variable's only home writes only the
# slot. The chunk-static half of that decision is memoized per slot
# (#18274); the process-wide conditions are still asked on every
# declaration, so a latch that flips after the memo was built is honored.

plan 8;

sub declares(int $n) {
    my $sum = 0;
    for ^$n -> $i {
        my $d = $i.Str.chars;
        my $e = $d + 1;
        $sum += $e;
    }
    $sum
}
is declares(12), 26, 'loop-local declarations, first run';
is declares(12), 26, 'and a second run through the memo';

sub reads-caller() { CALLER::<$*probe> }
sub has-probe() {
    my $*probe = 'seen';
    my $local = 'x';
    reads-caller() ~ $local
}
is has-probe(), 'seenx', 'a CALLER:: reader sees a dynamic beside a declared local';
is declares(12), 26, 'declarations still right after a reflective reader appeared';

sub fresh-each-time(int $n) {
    my @subs;
    for ^$n -> $i {
        my $v = $i * 10;
        @subs.push: -> { $v };
    }
    @subs.map({ .() }).join(',')
}
is fresh-each-time(3), '0,10,20', 'a closure captures each iteration\'s fresh variable';

sub typed-redeclare(int $n) {
    my @out;
    for ^$n {
        my Int $t = $_;
        @out.push: $t;
    }
    @out.join(',')
}
is typed-redeclare(3), '0,1,2', 'a typed declaration in a loop';

my $shadow = 'outer';
sub shadows() {
    my $shadow = 'inner';
    $shadow
}
is shadows(), 'inner', 'a declaration shadows a same-named unit lexical';
is $shadow, 'outer', 'and leaves the outer one alone';
