use Test;

# A hot `while` / `until` loop may run its condition and body natively,
# iteration after iteration (ADR-8819 D1). Everything that leaves an
# iteration early must behave as it does on the interpreted path: `next`,
# `last`, `redo`, labels, an exception from the condition or the body, a
# resumable warning, a `take`, and a condition that is a user `Bool`.
# Each loop runs well past the JIT threshold and the iteration-256 kernel
# retry, and each calls a method so that no loop kernel takes it instead.

plan 13;

sub counted() {
    my $i = 0; my $x = 0;
    while $i < 3000 { $i = $i + 1; $x = $x.succ }
    "$i $x"
}
is counted(), '3000 3000', 'a plain counted loop';

sub until-loop() {
    my $i = 0; my $s = 'a';
    until $i >= 2000 { $i = $i + 1; $s = $s.succ if $i %% 500 }
    "$i $s"
}
is until-loop(), '2000 e', 'until';

sub with-next() {
    my $i = 0; my $odd = 0;
    while $i < 3000 { $i = $i + 1; next if $i %% 2; $odd = $odd.succ }
    $odd
}
is with-next(), 1500, 'next skips the rest of the body';

sub with-last() {
    my $i = 0;
    while $i < 100000 { $i = $i.succ; last if $i == 1234 }
    $i
}
is with-last(), 1234, 'last ends the loop';

sub with-redo() {
    my $i = 0; my $redone = 0;
    while $i < 1000 {
        $i = $i.succ;
        if $i == 700 && $redone == 0 { $redone = 1; $i = $i - 1; redo }
    }
    "$i $redone"
}
is with-redo(), '1000 1', 'redo reruns the body';

sub labelled() {
    my $outer = 0; my $inner-total = 0;
    WALK: while $outer < 300 {
        $outer = $outer.succ;
        my $j = 0;
        while $j < 10 {
            $j = $j.succ;
            next WALK if $j == 5;
            $inner-total = $inner-total + 1;
        }
    }
    "$outer $inner-total"
}
is labelled(), '300 1200', 'next with a label leaves the inner loop';

sub body-dies() {
    my $i = 0;
    while $i < 5000 { $i = $i.succ; die "at $i" if $i == 3333 }
    CATCH { default { return .message } }
    'lived'
}
is body-dies(), 'at 3333', 'an exception from the body';

class Flaky { has $.n is rw = 0; method more() { $!n = $!n + 1; die "cond at $!n" if $!n == 2500; True } }
sub cond-dies() {
    my $f = Flaky.new; my $i = 0;
    while $f.more { $i = $i.succ }
    CATCH { default { return .message ~ " after $i" } }
    'lived'
}
is cond-dies(), 'cond at 2500 after 2499', 'an exception from the condition';

class Countdown { has $.n is rw; method Bool() { $!n = $!n - 1; $!n >= 0 } }
sub user-bool() {
    my $c = Countdown.new(n => 2000); my $i = 0;
    while $c { $i = $i.succ }
    $i
}
is user-bool(), 2000, 'a condition tested through a user Bool method';

sub warns() {
    my $i = 0; my $w = 0;
    {
        while $i < 2000 { $i = $i.succ; warn "w" if $i == 1500 }
        CONTROL { when CX::Warn { $w = $w + 1; .resume } }
    }
    "$i $w"
}
is warns(), '2000 1', 'a resumed warning continues the iteration';

sub gathered() {
    my $i = 0;
    my @a = gather { while $i < 2000 { $i = $i.succ; take $i if $i %% 400 } };
    @a.join(',')
}
is gathered(), '400,800,1200,1600,2000', 'take inside the loop';

sub lazy-gathered() {
    my $i = 0;
    my $seq = gather { while True { $i = $i.succ; take $i.Str } };
    $seq[1499]
}
is lazy-gathered(), '1500', 'a lazy gather suspends and resumes the loop';

sub phasers() {
    my $i = 0; my $nexts = 0; my $last = 0;
    while $i < 1000 {
        $i = $i.succ;
        NEXT { $nexts = $nexts + 1 }
        LAST { $last = $i }
    }
    "$i $nexts $last"
}
is phasers(), '1000 1000 1000', 'NEXT and LAST phasers';
