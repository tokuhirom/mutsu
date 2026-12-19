use Test;

# `.map` on a Seq an expression produced (`@a.kv.map(...)`) answers what the
# full method dispatch does: a deferred Seq over the elements, consumed once.

plan 13;

my @pt = 0.5e0, 1.5e0;

is-deeply @pt.kv.map(-> $i, $p { $i => $p * 2 }).List,
    (0 => 1e0, 1 => 3e0), 'two-parameter block over .kv';
is-deeply @pt.kv.map(-> $x { $x }).List, (0, 0.5e0, 1, 1.5e0),
    'one-parameter block sees every element';

# The callback runs when the result is consumed, not at the call.
my $calls = 0;
my $s = @pt.kv.map(-> $i, $p { $calls++; $p });
is $calls, 0, 'callback has not run at the call';
is $s.elems, 2, 'two results';
is $calls, 2, 'callback ran at consumption';

# The receiver is consumed by .map.
my $kv = @pt.kv;
my $m = $kv.map(-> $x { $x });
throws-like { $kv.map(-> $x { $x }) }, X::Seq::Consumed,
    'a Seq mapped once cannot be mapped again';
is $m.elems, 4, 'the first map still reads every element';

# A cached Seq can be read again.
my $cached = (1, 2, 3).Seq;
$cached.cache;
is-deeply $cached.map(* + 1).List, (2, 3, 4), 'cached Seq, first map';
is-deeply $cached.map(* + 1).List, (2, 3, 4), 'cached Seq, second map';

# An empty Seq.
is-deeply ().Seq.map(-> $x { $x }).List, (), 'empty Seq';

# .kv values are the array's containers: the callback writes through them.
my @w = 1, 2;
@w.kv.map(-> $i, $v is rw { $v *= 10 }).eager;
is-deeply @w, [10, 20], 'kv values are writable containers';

# A die in the callback surfaces at consumption.
my $d = (1, 2).Seq.map(-> $x { die "boom" if $x == 2; $x });
dies-ok { $d.eager }, 'die in callback at consumption';

# A map over a grep result (a deferred source) chains onto it.
my $grepped = (1, 2, 3, 4).Seq.grep(* > 1).map(-> $x { $x * 2 });
is-deeply $grepped.List, (4, 6, 8), 'map over a grep result';
