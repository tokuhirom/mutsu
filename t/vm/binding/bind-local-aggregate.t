use Test;

plan 12;

# `$t := @a` / `$t := %h` repeated in a loop (ADR-9291 K0): after the
# first run the bind is settled and the op does nothing, so every later
# observation must still see the same aliasing the general bind gives.
# Each sub reads an outer `my`, as module code reads its package lexicals.
my $tag = 'x';

sub array-alias() {
    my $t;
    my @a = 1, 2, 3;
    my $i = 0;
    while $i < 300 { $t := @a; $i++ }
    $t.push(4);
    @a.push(5);
    "$tag {@a.elems} {$t.elems} {$t[3]} {@a[3]}"
}
is array-alias(), 'x 5 5 4 4', 'a settled $t := @a still shares the array both ways';

sub hash-alias() {
    my $t;
    my %h = a => 1;
    my $i = 0;
    while $i < 300 { $t := %h; $i++ }
    $t<b> = 2;
    %h<c> = 3;
    "$tag {%h.keys.sort.join(',')} {$t.keys.sort.join(',')}"
}
is hash-alias(), 'x a,b,c a,b,c', 'a settled $t := %h still shares the hash both ways';

sub switches() {
    my $t;
    my @a = 1;
    my @b = 2, 2;
    my $i = 0;
    my $sum = 0;
    while $i < 300 {
        if $i %% 2 { $t := @a } else { $t := @b }
        $sum += $t.elems;
        $i++
    }
    "$tag $sum"
}
is switches(), 'x 450', 'alternating sources rebind each time';

sub source-rebound() {
    my $t;
    my @a = 1;
    my $i = 0;
    my $sum = 0;
    while $i < 300 {
        @a := [1, 2, 3] if $i == 150;
        $t := @a;
        $sum += $t.elems;
        $i++
    }
    "$tag $sum {$t.elems}"
}
is source-rebound(), 'x 600 3', 'a source rebound mid-loop is picked up';

sub assign-through() {
    my $t;
    my @a = 1, 2;
    my $i = 0;
    while $i < 300 { $t := @a; $i++ }
    @a = 7, 8, 9;
    "$tag {$t.join(',')}"
}
is assign-through(), 'x 7,8,9', 'a list assignment to the source shows through the alias';

sub immutable() {
    my $t;
    my @a = 1;
    my $i = 0;
    while $i < 300 { $t := @a; $i++ }
    $t = 5;
    CATCH { default { return "$tag {.^name}" } }
    "$tag none"
}
like immutable(), /^ 'x X::' /, 'assigning to a $ bound to an array still dies';

sub value-then-array() {
    my $t;
    my @a = 1, 2;
    my $i = 0;
    my $sum = 0;
    while $i < 300 {
        if $i == 100 { $t := 42 } else { $t := @a }
        $sum += $t ~~ Positional ?? $t.elems !! 0;
        $i++
    }
    "$tag $sum"
}
is value-then-array(), 'x 598', 'a value bind between array binds does not leave a stale alias';

sub closure-sees() {
    my $t;
    my @a = 1, 2;
    my &peek = { $t.elems };
    my $i = 0;
    my $sum = 0;
    while $i < 300 { $t := @a; $sum += peek(); $i++ }
    "$tag $sum"
}
is closure-sees(), 'x 600', 'a closure reading $t sees the bound array';

use nqp;
sub nqp-loop() {
    my int $i = 0;
    my $last;
    my @values = 1, 2, 3;
    nqp::while(nqp::islt_i($i, 1000), nqp::stmts(
        ($last := @values),
        ($i = nqp::add_i($i, 1))));
    @values.push(4);
    "$tag {$last.elems}"
}
is nqp-loop(), 'x 4', 'the nqp-shaped rebind loop aliases the array';

sub recursion($d) {
    my $t;
    my @a = $d xx $d;
    my $i = 0;
    while $i < 50 { $t := @a; $i++ }
    my $inner = $d > 1 ?? recursion($d - 1) !! '';
    "{$t.elems}$inner"
}
is recursion(4), '4321', 'each frame of a recursive routine keeps its own alias';

for 1..2 -> $round {
    my $t;
    my @a = $round xx 3;
    my $i = 0;
    while $i < 300 { $t := @a; $i++ }
    is "$tag {$t.sum}", "x {3 * $round}", "a mainline block run again re-binds (round $round)";
}
