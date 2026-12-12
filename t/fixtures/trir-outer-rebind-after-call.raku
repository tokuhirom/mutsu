# Fixture for t/vm/codegen/adr20992-trir-outer-rebind-after-call.t.
#
# A TRIR routine keeps a loaded copy of each free variable it has read and,
# after every call out, asks the variable's cell whether it still holds that
# copy (`trir::frame::refresh_outer_slots`, answered from the cell's `bound`
# word, `value::cell_bound`). Each callee here rebinds a free variable the
# caller has already read -- a string, an integer, an array -- so a stale
# answer would print the old value.

use nqp;

my $s = 'a';
my $n = 1;
my @arr = 1, 2;

sub grow-s(\x) { $s = $s ~ 'b'; Nil }
sub bump-n(\x) { $n = $n + 1; Nil }
sub same-n(\x) { $n = $n; Nil }
sub fill(\x) { @arr = 7, 8, 9; Nil }
sub poke(\x) { @arr[0] = 5; Nil }
sub show(\a) { a[0] ~ "," }

sub mainline-reader(\rounds) {
    my str $acc = '';
    for rounds.list {
        $acc = nqp::concat($acc, "$s:$n|");
        grow-s(1);
        bump-n(1);
        $acc = nqp::concat($acc, "$s:$n;");
        same-n(1);
        $acc = nqp::concat($acc, "$n;");
    }
    $acc = nqp::concat($acc, show(@arr));
    fill(1);
    $acc = nqp::concat($acc, show(@arr));
    poke(1);
    nqp::concat($acc, show(@arr))
}

say mainline-reader(^3);

# The same through a routine's own lexicals, read by its nested routines
# (the frame-lexical path).
sub outer-routine() {
    my $t = 'x';
    my @out;
    sub add(\v --> Nil) { @out.push(v) }
    sub stretch(\x --> Nil) { $t = $t ~ 'y' }
    sub replace(\x --> Nil) { @out = 'r' }
    sub walk(\rounds --> Nil) {
        for rounds.list {
            add($t);
            stretch(1);
            add($t);
        }
        replace(1);
        add(show(@out));
    }
    walk(^3);
    @out.join(',')
}

say outer-routine();
say outer-routine();
