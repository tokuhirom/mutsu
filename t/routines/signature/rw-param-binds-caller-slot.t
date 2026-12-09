use Test;

# An `is rw` / `is raw` parameter bound by the general binder (a signature
# with a slurpy, a multi candidate, ...) binds the caller's container:
# writes are visible while the call runs and after it dies, through a closure
# the callee creates, and from a `start` block (ADR-19693 D1, stage 3a).
# A sigilless `\x` parameter does the same (stage 3b). Every expected
# value was checked against rakudo.

plan 49;

sub inc($x is rw, *@rest) { $x++ }
sub set-to($x is rw, $v, *@) { $x = $v }
sub raw-set($x is raw, $v, *@) { $x = $v }

{
    sub f() { my $a = 1; inc($a); inc($a, 'extra'); $a }
    is f(), 3, 'a caller local is written through';
}

{
    sub f() {
        my $b = 0;
        my $seen;
        sub peek($x is rw, &probe, *@) { $x = 10; $seen = probe() }
        peek($b, { $b });
        $seen
    }
    is f(), 10, 'the caller sees the write during the call';
}

{
    sub f() {
        my $c = 0;
        sub boom($x is rw, *@) { $x = 42; die 'boom' }
        try boom($c);
        $c
    }
    is f(), 42, 'a write before a die is kept';
}

{
    sub f() {
        my $d = 0;
        sub later($x is rw, *@) { -> { $x = 99 } }
        my &w = later($d);
        w();
        $d
    }
    is f(), 99, 'a closure the callee returns writes the caller variable';
}

{
    sub f() {
        my $e = 0;
        sub bg($x is rw, *@) { await start { $x = 5 } }
        bg($e);
        $e
    }
    is f(), 5, 'a start block in the callee writes the caller variable';
}

{
    multi mm(Int $x is rw) { $x += 10 }
    multi mm(Str $x) { 'str' }
    sub f() { my $g = 1; mm($g); $g }
    is f(), 11, 'a multi candidate binds the caller variable';
}

{
    sub f() { my $h = 1; raw-set($h, 3); $h }
    is f(), 3, 'an is raw parameter binds the caller variable';
}

{
    sub f() { my $i = 1; set-to($i, 2); set-to($i, 3); $i }
    is f(), 3, 'repeated calls keep writing the same container';
}

{
    sub f() { my $j = 1; my $k := $j; set-to($k, 7); $j }
    is f(), 7, 'an argument bound to another variable writes that variable';
}

{
    sub f() { my $l = 1; inc($l); $l.VAR.name }
    is f(), '$l', 'the caller variable keeps its own name';
}

{
    sub rec($x is rw, $n, *@) { $x++; rec($x, $n - 1) if $n > 0 }
    sub f() { my $m = 0; rec($m, 3); $m }
    is f(), 4, 'a recursive relay of the rw parameter writes the caller variable';
}

{
    sub f() { my Int $n = 1; set-to($n, 'x'); $n }
    throws-like { f() }, X::TypeCheck::Assignment, 'the caller variable keeps its type constraint';
}

{
    sub w(\x, *@) { x = 5 }
    sub f() { my $a = 1; w($a); $a }
    is f(), 5, 'a sigilless parameter writes the caller variable';
}

{
    sub nm(\x, *@) { x.VAR.name }
    sub f() { my $b = 1; nm($b) }
    is f(), '$b', 'a sigilless parameter is the caller variable';
}

{
    sub ro(\x, *@) { try { x = 3 }; $! ?? 'died' !! 'ok' }
    is ro(42), 'died', 'a sigilless parameter bound to a value stays readonly';
}

{
    sub w(\x, *@) { x = 5 }
    sub relay(\x, *@) { w(x) }
    sub f() { my $c = 0; relay($c); $c }
    is f(), 5, 'a sigilless relay writes the caller variable';
}

{
    sub w(\x, *@) { x = 5 }
    sub f() { my $e = 1; await start { w($e) }; $e }
    is f(), 5, 'a sigilless parameter written from another thread';
}

{
    sub look(\x, *@) { x.VAR.^name }
    sub w(\x, *@) { x = 5 }
    sub f() { my $p = 1; look($p); w($p); $p }
    is f(), 5, 'a write after an earlier raw bind of the same variable';
}

{
    my class C {
        method set($x is rw, $v, *@) { $x = $v }
        method sl(\x, *@) { x = 6 }
        method peek($x is rw, &probe, *@) { $x = 11; probe() }
        method ro(\x, *@) { try { x = 3 }; $! ?? 'died' !! 'ok' }
    }
    sub f1() { my $a = 0; C.set($a, 7); $a }
    is f1(), 7, 'a method is rw parameter writes the caller variable';
    sub f2() { my $b = 0; C.sl($b); $b }
    is f2(), 6, 'a method sigilless parameter writes the caller variable';
    sub f3() { my $c = 0; C.peek($c, { $c }) }
    is f3(), 11, 'the caller sees a method write during the call';
    is C.ro(42), 'died', 'a method sigilless parameter bound to a value stays readonly';
    sub f4() { my $d = 0; C.new.set($d, 1); C.new.set($d, 2); $d }
    is f4(), 2, 'repeated method calls keep writing the same container';
}

{
    my class Keep {
        has $!x;
        method bind($y is rw) { $!x := $y }
        method get() { $!x }
    }
    sub f() { my $o = 10; my $k = Keep.new; $k.bind($o); $o = 11; $k.get }
    is f(), 11, 'an attribute bound to a method rw parameter is the caller variable';
    my $kept;
    sub keep($y is rw, *@) { my $z := $y; $kept := $z }
    sub g() { my $o = 1; keep($o); $o = 2; $kept }
    is g(), 2, 'a := from an rw parameter binds the caller variable';
}

{
    my class Setter { method set($x is rw, $v) { $x = $v } }
    sub f() {
        my $c = 0;
        my &read = { $c };
        set-to($c, 4);
        my $first = read();
        Setter.set($c, 5);
        ($first, read(), $c)
    }
    is-deeply f(), (4, 5, 5), 'a closure-captured caller variable is written through';
    sub g() {
        my $d = 0;
        my &bump = { $d++ };
        bump();
        set-to($d, 10);
        bump();
        $d
    }
    is g(), 11, 'a captured variable keeps one container across rw calls and closure writes';
}

{
    my $foo;
    my $test = -> $arg is rw { $foo =:= $arg };
    ok $test($foo), 'an rw parameter is =:= to the captured caller variable';
}

{
    sub f() {
        my $i = 0;
        my &step = { inc($i); inc($i, 'x') };
        step();
        step();
        $i
    }
    is f(), 4, 'a closure passes its free variable to an rw parameter';
    sub g() {
        my $j = 0;
        my &boom = { sub b($x is rw, *@) { $x = 7; die 'no' }; try b($j) };
        boom();
        $j
    }
    is g(), 7, 'a write to a free variable before a die is kept';
    my class M { method set($x is rw, $v, *@) { $x = $v } }
    sub h() { my $k = 0; my &s = { M.set($k, 9) }; s(); $k }
    is h(), 9, 'a closure passes its free variable to a method rw parameter';
}

{
    sub st(\c, $v, *@) { c = $v; c.VAR.name }
    sub re(\c, $v) { st(c, $v) }
    sub re2(\c, $v) { re(c, $v) }
    sub f() { my $x = 0; my $n = re($x, 1); ($x, $n, $x.VAR.name) }
    is-deeply f(), (1, '$x', '$x'), 'a relayed sigilless parameter binds the caller variable';
    sub g() { my $y = 'a'; re2($y, 'b'); $y }
    is g(), 'b', 'two sigilless relays deep';
    sub h() { my $z = 0; re($z, 1); re($z, 2); $z }
    is h(), 2, 'repeated sigilless relays keep one container';
}

# A `*@a is raw` slurpy element and a `|c` capture element bind the caller's
# container too (stage 4).
{
    sub sraw(*@a is raw) { @a[0] = 5 }
    sub cset(|c) { c[0] = 7 }
    sub both(*@a is raw) { @a[0]++; @a[1]++ }
    sub f() { my $a = 1; my $b = 10; both($a, $b); "$a $b" }
    is f(), '2 11', 'raw slurpy elements write the caller variables';
    sub g() { my $a = 1; cset($a); ($a, $a.VAR.name) }
    is-deeply g(), (7, '$a'), 'a capture element writes the caller variable';
    sub ro-s($x) { sraw($x) }
    sub ro-c($x) { cset($x) }
    dies-ok { ro-s(1) }, 'a readonly parameter stays readonly through a raw slurpy';
    dies-ok { ro-c(1) }, 'a readonly parameter stays readonly through a capture';
    sub nm(*@a is raw) { @a[0].VAR.name }
    sub h() { my $a = 1; nm($a) }
    is h(), '$a', 'a raw slurpy element is the caller variable';
    sub ss(*@a is raw) { @a[0] = 'x' }
    sub i() { my Int $a = 1; ss($a) }
    throws-like { i() }, X::TypeCheck::Assignment,
        'a raw slurpy element keeps the caller variable type constraint';
    sub keep(*@a is raw) { -> { @a[0] = 99 } }
    sub j() { my $a = 1; my &w = keep($a); w(); $a }
    is j(), 99, 'a closure over a raw slurpy writes the caller variable later';
    sub k() { my $a = 1; my &c = { $a }; sraw($a); ($a, c()) }
    is-deeply k(), (5, 5), 'a closure-captured caller variable sees the write';
    sub l() { my $a = 1; for ^3 { sraw($a) }; $a }
    is l(), 5, 'raw slurpy calls in a loop';
    sub relay(|c) { cset(|c) }
    sub m() { my $a = 1; relay($a); $a }
    is m(), 7, 'a relayed capture writes the caller variable';
    sub n() { my $a = 1; my $b := $a; sraw($b); $a }
    is n(), 5, 'a raw slurpy element bound through an alias';
}

# A raw slurpy's element is the caller's container, so relaying it as an
# argument (`r1(@a[0])`) binds that container (#20772).
{
    sub r1(*@a is raw) { @a[0]++ }
    sub r0(*@a is raw) { r1(@a[0]) }
    sub f() { my $a = 1; r0($a); $a }
    is f(), 2, 'a raw slurpy element relayed to another raw slurpy';
    sub rec(*@a is raw) { @a[0]++; rec(@a[0]) if @a[0] < 4 }
    sub g() { my $a = 1; rec($a); $a }
    is g(), 4, 'a recursive relay of a raw slurpy element';
    sub p($x is rw) { $x++ }
    sub r2(*@a is raw) { p(@a[0]) }
    sub h() { my $a = 1; r2($a); $a }
    is h(), 2, 'a raw slurpy element passed to an is rw parameter';
    sub r3(*@a is raw) { p(@a[0]) }
    dies-ok { r3(1) }, 'a raw slurpy element bound to a value stays a value';
}
