use Test;

# The `$CALLER::` / `$DYNAMIC::` chain is the env each `callframe_stack` entry
# records; there is no separate env stack beside it (#7565). So a write through
# `$CALLER::` lands in the same frame `callframe(1).my` reads, a dynamic's
# write in a callee still reaches the caller on return, and a deeper reader
# still finds its frame through a light call in between.

plan 5;

sub setter() { $CALLER::x = 42 }
sub reader() { callframe(1).my<$x> }
sub outer() {
    my $x is dynamic = 1;
    setter();
    is $x, 42, '$CALLER:: write reaches the caller';
    is reader(), 42, 'callframe(1).my sees the written value';
}
outer();

sub dyn-setter() { $*d = 'set' }
sub outer2() { my $*d = 'orig'; dyn-setter(); $*d }
is outer2(), 'set', 'a dynamic written in a callee is the caller\'s on return';

sub lvl2() { $CALLER::CALLER::y }
sub lvl1() { lvl2() }
sub top() { my $y is dynamic = 'deep'; lvl1() }
is top(), 'deep', '$CALLER::CALLER:: reads past a light frame';

sub dyn-reader() { $*e }
sub mid() { dyn-reader() }
sub top2() { my $*e = 'found'; mid() }
is top2(), 'found', '$*e is found through intermediate frames';
