use Test;
use lib $?FILE.IO.parent(2).add('lib').Str;
use SigillessRelay;

# #19897: a sigilless parameter that one of a module's subs passes on to
# another of its subs still binds the caller's container, so the inner sub's
# write reaches the caller's variable (Crane's `t/set.rakutest`). The same
# relay written in a script always worked. Checked against rakudo.

plan 8;

{
    my $x = 0;
    relay-private($x, 1);
    is $x, 1, 'a write through a relayed \c reaches the caller (private inner sub)';
}

{
    my $x = 0;
    is relay-kind($x), 'Scalar', 'the relayed \c is still the caller\'s Scalar';
}

{
    my $x = 0;
    relay-exported($x, 2);
    is $x, 2, 'a write through a relayed \c reaches the caller (exported inner sub)';
}

{
    my $x = 0;
    relay-twice($x, 3);
    is $x, 3, 'two relays deep';
}

{
    my $x = 0;
    Relay.set($x, 4);
    is $x, 4, 'a method relaying to a class-scoped sub';
}

{
    my $x = 0;
    Relay.set-at($x, :path(), :value(5));
    is $x, 5, 'a method with a named aggregate relaying to a class-scoped sub';
}

{
    my @a = 1, 2;
    relay-private(@a[1], 9);
    is @a, [1, 9], 'an array element relayed by \c';
}

{
    sub caller-frame() { my $y = 'a'; relay-private($y, 'b'); $y }
    is caller-frame(), 'b', 'a routine\'s own variable';
}
