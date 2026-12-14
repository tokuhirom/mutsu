use Test;

# A hot C-style `loop (init; cond; step)` may run its condition, body and step
# natively, iteration after iteration (ADR-8819 D1, #18034). Everything that
# leaves an iteration early must behave as it does on the interpreted path:
# `next` (the step still runs), `last`, `redo` (the step does not run), labels,
# an exception from the condition, the body or the step, a resumable warning
# from the body or the step, and a `take`. Each loop runs well past the JIT
# threshold and the iteration-256 kernel retry, and each calls a method so
# that no loop kernel takes it instead.

plan 15;

sub counted() {
    my $x = 0; my $i;
    loop ($i = 0; $i < 3000; $i = $i.succ) { $x = $x.succ }
    "$i $x"
}
is counted(), '3000 3000', 'a plain counted loop';

sub native-decl() {
    my int $hits = 0;
    loop (my int $p = 1; $p <= 5000; $p++) {
        my int $m = $p %% 7 && !($p >= 100 && $p <= 200);
        $hits = $hits + 1 if $m;
    }
    $hits
}
is native-decl(), 714 - 14, 'a native int declared in the body every iteration';

sub with-next() {
    my $odd = 0; my $steps = 0;
    loop (my $i = 0; $i < 3000; $i = $i.succ, $steps = $steps.succ) {
        next if $i %% 2;
        $odd = $odd.succ;
    }
    "$odd $steps"
}
is with-next(), '1500 3000', 'next skips the rest of the body and runs the step';

sub with-last() {
    my $i;
    loop ($i = 0; $i < 100000; $i = $i.succ) { last if $i == 1234 }
    $i
}
is with-last(), 1234, 'last ends the loop before the step';

sub with-redo() {
    my $redone = 0; my $body = 0; my $i;
    loop ($i = 0; $i < 1000; $i = $i.succ) {
        $body = $body.succ;
        if $i == 700 && $redone == 0 { $redone = 1; redo }
    }
    "$i $redone $body"
}
is with-redo(), '1000 1 1001', 'redo reruns the body without the step';

sub labelled() {
    my $outer = 0; my $inner-total = 0;
    WALK: loop (my $o = 0; $o < 300; $o = $o.succ) {
        $outer = $outer.succ;
        loop (my $j = 1; $j <= 10; $j = $j.succ) {
            next WALK if $j == 5;
            $inner-total = $inner-total + 1;
        }
    }
    "$outer $inner-total"
}
is labelled(), '300 1200', 'next with a label leaves the inner loop';

sub body-dies() {
    loop (my $i = 0; $i < 5000; $i = $i.succ) { die "at $i" if $i == 3333 }
    CATCH { default { return .message } }
    'lived'
}
is body-dies(), 'at 3333', 'an exception from the body';

class Stepper { has $.n is rw = 0; method step() { $!n = $!n + 1; die "step at $!n" if $!n == 2500; $!n } }
sub step-dies() {
    my $s = Stepper.new; my $body = 0;
    loop (my $i = 0; $i < 5000; $i = $s.step) { $body = $body.succ }
    CATCH { default { return .message ~ " after $body" } }
    'lived'
}
is step-dies(), 'step at 2500 after 2500', 'an exception from the step';

class Flaky { has $.n is rw = 0; method more() { $!n = $!n + 1; die "cond at $!n" if $!n == 2500; True } }
sub cond-dies() {
    my $f = Flaky.new; my $body = 0;
    loop (my $i = 0; $f.more; $i = $i.succ) { $body = $body.succ }
    CATCH { default { return .message ~ " after $body" } }
    'lived'
}
is cond-dies(), 'cond at 2500 after 2499', 'an exception from the condition';

sub body-warns() {
    my $w = 0; my $i;
    {
        loop ($i = 0; $i < 2000; $i = $i.succ) { warn "w" if $i == 1500 }
        CONTROL { when CX::Warn { $w = $w + 1; .resume } }
    }
    "$i $w"
}
is body-warns(), '2000 1', 'a resumed warning in the body continues the iteration';

class WarnStep { has $.n is rw = 0; method step() { $!n = $!n + 1; warn "s" if $!n == 1500; $!n } }
sub step-warns() {
    my $s = WarnStep.new; my $w = 0; my $i; my $body = 0;
    {
        loop ($i = 0; $i < 2000; $i = $s.step) { $body = $body.succ }
        CONTROL { when CX::Warn { $w = $w + 1; .resume } }
    }
    "$i $w $body {$s.n}"
}
is step-warns(), '2000 1 2000 2000', 'a resumed warning in the step runs the step once';

sub gathered() {
    my @a = gather { loop (my $i = 1; $i <= 2000; $i = $i.succ) { take $i if $i %% 400 } };
    @a.join(',')
}
is gathered(), '400,800,1200,1600,2000', 'take inside the loop';

sub lazy-gathered() {
    my $seq = gather { loop (my $i = 1; True; $i = $i.succ) { take $i.Str } };
    $seq[1499]
}
is lazy-gathered(), '1500', 'a lazy gather suspends and resumes the loop';

sub phasers() {
    my $nexts = 0; my $last = 0; my $i;
    loop ($i = 0; $i < 1000; $i = $i.succ) {
        NEXT { $nexts = $nexts + 1 }
        LAST { $last = $i }
    }
    "$i $nexts $last"
}
is phasers(), '1000 1000 1000', 'NEXT and LAST phasers';

sub no-step() {
    my $i = 0;
    loop (; $i < 3000;) { $i = $i.succ }
    $i
}
is no-step(), 3000, 'a C-style loop without a step';
