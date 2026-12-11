use Test;

# Loading Test latches the immediate-caller reader flag (its `CALLER::`), so
# every light call pushes a caller-frame entry. Nothing in this file reads
# deeper caller frames by name (no `nqp::getlexcaller`, no `CALLER::CALLER::`),
# so those entries defer copying the calling frame's slot-only locals (#7565):
# `callframe(N).my` must still see them. (`throws-like`'s EVAL in the caller's
# frame is pinned by t/vm/scope/caller-lexical-sees-slot-only-locals.t.)

plan 4;

sub inner() { callframe(2).my<$v> }
sub middle($a) { inner() }
my $v = 42;
my &keep = { $v };
$v++;
my $got = middle(1);
is $got, 43, 'callframe(2).my sees a local of the frame a light call was made from';
$v = 50;
$got = middle(2);
is $got, 50, 'and its latest store, read when the frame is built';

sub light-loop($n) { my $s = 0; $s += $_ for ^$n; $s }
my $total = 0;
$total += light-loop(4) for ^3;
is $total, 18, 'a hot loop of light calls computes the same';
is-deeply (^3).map({ light-loop($_) }).List, (0, 0, 1), 'light calls from a closure';
