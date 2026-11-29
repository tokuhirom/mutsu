use v6;
use Test;

# A sigilless parameter bound to the caller's `$_` aliases it: a write through
# the parameter reaches the caller's topic, and a call that writes nothing
# leaves it exactly as it was. Exercised from a loop inside a routine, where
# the call takes the positional-light bind, with value types (whose identity
# test is structural) and with containers. (`given $t { f($_) }` writing
# back to `$t` is t/control/given-topic-container-alias.t.)

plan 7;

sub set-to(\x, \v --> Nil) { x = v }
sub reads(\x) { x }
sub bump(\x --> Nil) { x = x + 1 }

sub run-same() {
    my @seen;
    for 1, 2, 3 { reads($_); @seen.push($_) }
    @seen
}
is-deeply run-same(), [1, 2, 3], 'a call that writes nothing leaves the topic';

sub run-equal() {
    my $s = 'same';
    given $s { set-to($_, 'same'); }
    $s
}
is run-equal(), 'same', 'writing an equal value keeps the value';

sub run-array() {
    my @a = 1, 2, 3;
    for @a { bump($_) }
    @a
}
is-deeply run-array(), [2, 3, 4], 'loop elements written through a sigilless param';

sub run-hash-values() {
    my %h = a => 1, b => 2;
    for %h.values { bump($_) }
    %h.sort.List
}
is-deeply run-hash-values(), (a => 2, b => 3), 'hash values written through a sigilless param';

sub run-many() {
    my $n = 0;
    for ^5 { my $x = $_; given $x { bump($_); $n += $_ } }
    $n
}
is run-many(), 15, 'repeated calls each see their own topic';

sub run-readonly() {
    my $ok = False;
    for 1 { set-to($_, 2); CATCH { default { $ok = True } } }
    $ok
}
ok run-readonly(), 'a read-only topic still refuses the write';

sub nested(\obj) { with obj { reads($_) } }
is nested(7), 7, 'a sigilless call inside `with` on a sigilless param';
