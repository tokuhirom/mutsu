use Test;

# A plain `=` store into a slot that holds its variable's own cell -- a
# `state` scalar (named or the anonymous `$`) or a captured scalar -- is
# written through that cell (#7573). Every observer of the cell must see it.

plan 12;

# Anonymous state scalar: the callee's `$ = 42` is its return value.
{
    sub foo () { $ = 42 }
    my $last;
    for ^5 { $last = ($ = foo) }
    is $last, 42, 'anonymous state store returns the stored value';
}

# Named state scalar keeps its value across calls.
{
    sub counter () { state $n = 0; $n = $n + 1; $n }
    counter() for ^4;
    is counter(), 5, 'named state scalar accumulates through plain stores';
}

# A state scalar stored and re-read inside a loop.
{
    sub f () {
        state $s = 'a';
        $s = $s ~ 'b';
        $s
    }
    f() for ^2;
    is f(), 'abbb', 'state Str store is visible to the next call';
}

# Re-entrant call observes the outer frame's store.
{
    my @seen;
    sub r ($d) {
        state $x = 0;
        $x = $d;
        r($d + 1) if $d < 2;
        @seen.push($x);
    }
    r(0);
    is @seen.join(','), '2,2,2', 're-entrant frames share one state container';
}

# Each closure clone has its own state.
{
    my @subs = (^2).map({ sub () { state $k = 0; $k = $k + 10; $k } });
    @subs[0]() for ^3;
    is @subs[1](), 10, 'a second closure clone has its own state scalar';
    is @subs[0](), 40, 'the first clone kept its own count';
}

# A captured `my` scalar written in a loop is seen by its closure.
{
    my $c = 0;
    my &peek = -> { $c };
    $c = $_ for ^7;
    is peek(), 6, 'a captured scalar store is visible to the closure';
}

# A typed state scalar still type-checks its stores.
{
    sub t ($v) { state Int $i = 0; $i = $v; $i }
    t(1);
    throws-like { t('x') }, X::TypeCheck::Assignment,
        'a typed state scalar rejects a mistyped store';
    is t(3), 3, 'a typed state scalar accepts a matching store';
}

# A captured scalar bound to a Proxy runs its STORE.
{
    my $stored;
    my $x := Proxy.new(FETCH => -> $ { $stored }, STORE => -> $, $n { $stored = $n * 2 });
    sub p ($v) { $x = $v; $x }
    is p(5), 10, 'a store into a captured Proxy-bound scalar runs STORE';
}

# Assigning Nil resets an untyped state scalar.
{
    sub n ($v) { state $x = 1; $x = $v; $x }
    n(7);
    is n(Nil).raku, 'Any', 'Nil stored into a state scalar reads as Any';
}

# The anonymous state scalar counts across a loop, as rakudo does.
{
    my @r;
    for ^3 { @r.push($++) }
    is @r.join(','), '0,1,2', 'anonymous state scalar increments across iterations';
}
