use Test;

# ADR-19693 stage 1: an `is rw` / `is raw` / sigilless parameter binds the
# caller's container, and a readonly source has none. Every expectation here
# is rakudo 2026.11's answer.

plan 41;

sub inc($x is rw) { $x++ }

# Writes go through the caller's container.
{
    my $a = 1; inc($a);
    is $a, 2, 'is rw writes the caller variable';

    my $b = 1;
    sub peek-later($x is rw, &f) { $x = 10; f() }
    my $seen;
    peek-later($b, { $seen = $b });
    is $seen, 10, 'a write is visible to the caller during the call';

    sub die-mid($x is rw) { $x = 42; die "boom" }
    my $c = 1; try die-mid($c);
    is $c, 42, 'a write before a die stays';

    sub outer-rw($x is rw) { my &g = { $x = 99 }; g() }
    my $d = 1; outer-rw($d);
    is $d, 99, 'a closure in the callee writes the caller variable';

    sub thread-rw($x is rw) { start { $x = 5 } }
    my $e = 1; await thread-rw($e);
    is $e, 5, 'a thread started by the callee writes the caller variable';
}

# Relays.
{
    sub raw-relay($x is raw) { inc($x) }
    my $a = 1; raw-relay($a);
    is $a, 2, 'is raw relays the container';

    sub sigil-relay(\x) { inc(x) }
    my $b = 1; sigil-relay($b);
    is $b, 2, 'a sigilless parameter relays the container';

    sub copy-relay($x is copy) { inc($x); $x }
    my $c = 1;
    is copy-relay($c), 2, 'is copy relays its own copy';
    is $c, 1, '... and leaves the caller alone';

    sub crelay(|c) { inc(|c) }
    my $d = 1; crelay($d);
    is $d, 2, 'a capture relays the container';

    sub rawslurp(*@a is raw) { @a[0]++ }
    my $e = 1; rawslurp($e);
    is $e, 2, 'an is raw slurpy binds the container';

    sub ninc(:$x! is rw) { $x++ }
    my $f = 1; ninc(:x($f));
    is $f, 2, 'a named is rw parameter binds the container';
}

# Elements, methods, blocks, dispatch.
{
    my @a = 1, 2; inc(@a[0]);
    is-deeply @a, [2, 2], 'an array element';
    my %h = a => 1; inc(%h<a>);
    is %h<a>, 2, 'a hash element';

    my class C { method bump($x is rw) { $x++ } }
    my $m = 1; C.new.bump($m);
    is $m, 2, 'a method';

    my &cl = -> $x is rw { $x = 7 };
    my $n = 1; cl($n);
    is $n, 7, 'a pointy block';

    proto pinc($ is rw) {*}
    multi pinc($x is rw) { $x++ }
    my $p = 1; pinc($p);
    is $p, 2, 'a proto';

    multi cinc(Int $x is rw) { callsame; $x += 10 }
    multi cinc($x is rw) { $x++ }
    my $q = 1; cinc($q);
    is $q, 12, 'callsame keeps the container';

    sub winc($x is rw) { $x++ }
    &winc.wrap(-> $x is rw { callsame; $x *= 3 });
    my $r = 1; winc($r);
    is $r, 6, 'a wrapper keeps the container';
}

# Types, natives, Proxy, binds to containers.
{
    sub setstr($x is rw) { $x = "str" }
    my Int $a = 1;
    throws-like { setstr($a) }, X::TypeCheck::Assignment,
        "the caller's type constraint holds through is rw";
    is $a, 1, '... and the value is unchanged';

    sub ninc2(int $x is rw) { $x++ }
    my int $b = 1; ninc2($b);
    is $b, 2, 'a native is rw';

    my $store = 1;
    my $p := Proxy.new(FETCH => -> $ { $store }, STORE => -> $, $v { $store = $v * 2 });
    inc($p);
    is $store, 4, 'a Proxy is a container';

    my $c0 = 1; my $c := $c0; inc($c);
    is $c0, 2, 'a variable bound to a container writes through';

    my $d := 5; my $d0 = 1; $d := $d0; inc($d);
    is $d0, 2, 'a variable rebound from a value to a container writes through';

    my @e = 1, 2; my $e := @e[0]; inc($e);
    is-deeply @e, [2, 2], 'a variable bound to an element writes the element';
}

# Readonly sources have no container: an is rw parameter refuses them.
{
    sub ro($x) { $x = 1 }
    my $a = 1;
    dies-ok { ro($a) }, 'a plain parameter is readonly';

    sub plain-relay($x) { inc($x) }
    my $b = 1;
    throws-like { plain-relay($b) }, X::Parameter::RW, 'a plain parameter relayed to is rw';
    is $b, 1, '... leaves the caller alone';

    throws-like { inc(5) }, X::Parameter::RW, 'a literal';

    my \h = 5;
    throws-like { inc(h) }, X::Parameter::RW, 'a readonly sigilless term';

    # #19694: a variable bound to a value.
    my $i := 5;
    throws-like { inc($i) }, X::Parameter::RW, 'a variable bound to a value (sub)';
    my class D { method inc($x is rw) { $x++ } }
    throws-like { D.inc($i) }, X::Parameter::RW, 'a variable bound to a value (method)';
    multi minc($x is rw) { $x++ }
    throws-like { minc($i) }, X::Multi::NoMatch, 'a variable bound to a value (multi)';
    is $i, 5, '... is never written';
    # The same calls made directly, not from a closure over $i.
    try inc($i);
    isa-ok $!, X::Parameter::RW, 'a variable bound to a value, called directly (sub)';
    try minc($i);
    isa-ok $!, X::Multi::NoMatch, 'a variable bound to a value, called directly (multi)';
    is $i, 5, '... is never written either';

    sub ro-bind($x) { my $y := $x; inc($y) }
    throws-like { ro-bind(my $k = 1) }, X::Parameter::RW,
        'a variable bound to a readonly parameter';

    sub raw-value($x is raw) { inc($x) }
    throws-like { raw-value(5) }, X::Parameter::RW, 'an is raw parameter bound to a value';

    my @f = 1, 2;
    throws-like { for @f -> $x { inc($x) } }, X::Parameter::RW,
        'a pointy for parameter is a readonly alias';
}
