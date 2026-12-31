use Test;

# An only method's `where` clause runs in the method's own frame, but a call
# is refused by the same parameter, and after the same clauses, as when each
# parameter is bound and checked in turn.

my @ran;
sub note-run($what) { @ran.push($what); True }

subset Small of Int where { $_ < 10 };
class K { }

class C {
    method code(&a where { .defined }) { 'ran' }
    method code-then(&a where { .defined }, Int $b) { 'ran' }
    method int($a where { note-run('a'); $_ > 0 }, Int $b) { "ok $b" }
    method defined($a where { note-run('a'); $_ > 0 }, Int:D $b) { "ok $b" }
    method uint($a where { note-run('a'); $_ > 0 }, UInt $b) { "ok $b" }
    method class($a where { note-run('a'); $_ > 0 }, K $b) { 'ok' }
    method small($a where { note-run('a'); $_ > 0 }, Small $b) { "ok $b" }
    method agg($a where { note-run('a'); $_ > 0 }, @b) { "ok @b[]" }
    method named($a where { note-run('a'); $_ > 0 }, Int :$b) { "ok $b" }
    method native($a where { note-run('a'); $_ > 0 }, int $b) { "ok $b" }
    method both($a where { note-run('a') }, $b where { note-run('b'); $_ > 0 }, Int $c) { "ok $c" }
    method once($a where { once { note-run('once') }; True }) { 'ok' }
}

my $c = C.new;

# The refusal's message names the parameter; the clauses that ran are told apart
# by name (rakudo asks a refused one twice, for its message).
sub refused(&call, $param, @clauses, $what) {
    @ran = ();
    my $message = do { try { call() }; $! ?? $!.message !! 'no exception' };
    ok $message.contains("'$param'"), "$what: refused at $param" or diag $message;
    is-deeply @ran.unique.List, @clauses.List, "$what: the clauses that ran";
}

for ^3 -> $round {
    # A few calls that pass, so that the later rounds meet a decided plan.
    if $round {
        for ^3 {
            $c.int(1, 2); $c.defined(1, 2); $c.uint(1, 2); $c.class(1, K.new);
            $c.small(1, 2); $c.agg(1, [1]); $c.named(1, b => 2); $c.native(1, 2);
            $c.both(1, 2, 3); $c.code({ 1 }); $c.code-then({ 1 }, 2);
        }
    }
    my $n = "round $round";
    refused { $c.code(5) }, '&a', (), "$n, a number for &a";
    refused { $c.code('x') }, '&a', (), "$n, a string for &a";
    refused { $c.code-then(5, 1) }, '&a', (), "$n, a number for &a before an Int";
    refused { $c.int(-1, 'x') }, '$a', ('a',), "$n, Int";
    refused { $c.int(1, 'x') }, '$b', ('a',), "$n, Int, the clause holds";
    refused { $c.defined(-1, Int) }, '$a', ('a',), "$n, Int:D";
    refused { $c.uint(-1, -3) }, '$a', ('a',), "$n, UInt";
    refused { $c.uint(1, -3) }, '$b', ('a',), "$n, UInt, the clause holds";
    refused { $c.class(-1, 3) }, '$a', ('a',), "$n, a class";
    refused { $c.small(-1, 30) }, '$a', ('a',), "$n, a subset";
    refused { $c.small(1, 30) }, '$b', ('a',), "$n, a subset, the clause holds";
    refused { $c.agg(-1, 3) }, '$a', ('a',), "$n, an array";
    refused { $c.agg(1, 3) }, '@b', ('a',), "$n, an array, the clause holds";
    refused { $c.named(-1, b => 'x') }, '$a', ('a',), "$n, a named Int";
    refused { $c.named(1, b => 'x') }, '$b', ('a',), "$n, a named Int, the clause holds";
    refused { $c.native(-1, 'x') }, '$a', ('a',), "$n, a native int";
    refused { $c.both(1, -1, 'x') }, '$b', ('a', 'b'), "$n, two clauses";
    refused { $c.both(1, 1, 'x') }, '$c', ('a', 'b'), "$n, two clauses that hold";

    is $c.code({ 1 }), 'ran', "$n, a block for &a";
    is $c.code(&note-run), 'ran', "$n, a sub for &a";
    is $c.int(1, 2), 'ok 2', "$n, accepted";
    is $c.small(1, 2), 'ok 2', "$n, accepted by a subset";
    is $c.named(1, b => 2), 'ok 2', "$n, accepted with a named argument";
}

class Child is C {
    method code(&a) { callsame }
    method int($a, $b) { callsame }
}
my $child = Child.new;
$child.int(1, 2) for ^3;
refused { $child.int(-1, 'x') }, '$a', ('a',), 'through callsame';
my $code = C.^lookup('code');
refused { $code($c, 5) }, '&a', (), 'through a Method object';
refused { $c.C::code(5) }, '&a', (), 'through a qualified name';

@ran = ();
$c.once(1) for ^5;
is @ran.elems, 5, 'a once in a clause runs on every call';
C.^lookup('once').wrap(-> |args { callsame });
@ran = ();
$c.once(1) for ^5;
is @ran.elems, 5, '... and of a wrapped method';

done-testing;
