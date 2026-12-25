# Calls of small methods from a compiled body (ADR-22989 N4): a callee that
# only computes a value runs without a call; every other one still sees the
# frames, the stores and the errors a call has.
use Test;

plan 45;

my $N = 700;

class P {
    has $.x is rw;
    has $.y;
    has @.log;
    method sum2() { $!x + $!y }
    method scaled($k) { $!x * $k }
    method setx($v) { $!x = $v }
    method bump() { $!x = $!x + 1; self }
    method pick($k) { if $k > 3 { return $!x } ; $!y }
    method where-am-i() { callframe(1).code.?name // '?' }
    method boom($k) { die "boom at $k" if $k == 650; $k }
    method typed(Int $k --> Int) { $k + $!y }
    method note($v) { @!log.push($v); @!log.elems }
}

class U {
    has $.p;
    has $!q;
    has $!t = 0;
    submethod TWEAK { $!q = $!p }
    method total() { $!t }

    method pure($a) { $!q.sum2 + $a }
    method with-arg($a) { $!q.scaled($a) + $!q.scaled(2) }
    method chain($a) { $!q.bump.sum2 + $a }
    method set-read($a) { $!q.setx($a); $!q.sum2 }
    method branch($a) { $!q.pick($a % 8) }
    method frame($a) { my $s = $!q.sum2; $!q.where-am-i }
    method dies($a) { my $s = $!q.sum2; $!q.boom($a) + $s }
    method typed($a) { $!q.typed($a) }
    method pushes($a) { my $s = $!q.sum2; $!q.note($s + $a) }

    # A store of the body itself, then a leaf that reads it.
    method !cur() { $!t * 2 }
    method own($a) { $!t = $a; self!cur }
    method public-cur() { $!t * 3 }
    method own-public($a) { $!t = $a + 1; self.public-cur }
    method count($a) { $!t = $!t + $!q.sum2; $!t = $!t + $!q.sum2; $a }
}

sub run-all($u, $name, $n = $N) { my $r; for ^$n -> $i { $r = $u."$name"($i) }; $r }
sub fresh() { U.new(p => P.new(x => 3, y => 4)) }

{
    my $u = fresh;
    my $r; my $s = 0;
    for ^$N -> $i { $s += $u.pure($i) }
    is $s, (^$N).sum + 7 * $N, 'a computed value';
    $s = 0;
    for ^$N -> $i { $s += $u.with-arg($i) }
    is $s, 3 * (^$N).sum + 6 * $N, 'arguments';
    $s = 0;
    for ^$N -> $i { $s += $u.branch($i) }
    is $s, (^$N).map({ $_ % 8 > 3 ?? 3 !! 4 }).sum, 'a callee with branches';
    $s = 0;
    for ^$N -> $i { $s += $u.typed($i) }
    is $s, (^$N).sum + 4 * $N, 'typed parameter and return';
    dies-ok { $u.typed('a') }, 'a wrong argument still fails';
    is $u.typed(5), 9, 'and the next call runs';
}

{
    my $u = fresh;
    my $r;
    for ^$N -> $i { $r = $u.chain($i) }
    is $r, 3 + $N + 4 + $N - 1, 'a callee that stores and returns self';
    is $u.p.x, 3 + $N, 'its stores';
    for ^$N -> $i { $r = $u.set-read($i) }
    is $r, $N - 1 + 4, 'a setter, then a read of what it set';
}

{
    my $u = fresh;
    my $ok = 0;
    for ^$N -> $i { $ok++ if $u.own($i) == $i * 2 }
    is $ok, $N, 'a private leaf reads the store before it';
    $ok = 0;
    for ^$N -> $i { $ok++ if $u.own-public($i) == ($i + 1) * 3 }
    is $ok, $N, 'a public leaf on self reads the store before it';
}

{
    my $u = fresh;
    $u.count($_) for ^$N;
    is $u.total, 14 * $N, 'stores around leaf calls happen once';
}

{
    my $u = fresh;
    my $r;
    for ^$N -> $i { $r = $u.frame($i) }
    is $r, 'frame', 'callframe in a callee after a leaf call';
}

{
    my $u = fresh;
    my $died;
    for ^$N -> $i { try { $u.dies($i); CATCH { default { $died = $_ } } } }
    is $died.message, 'boom at 650', 'an error of a callee after a leaf call';
    my $bt = $died.backtrace.full;
    # (Rakudo prints this frame only until its optimizer inlines the method.)
    ok $bt.contains('method boom'), 'its backtrace names the callee';
    ok $bt.contains('method dies'), 'and the body that called it';
}

{
    my $u = fresh;
    my $r;
    for ^$N -> $i { $r = $u.pushes($i) }
    is $r, $N, 'an effect of a callee after a leaf call happens once';
    is $u.p.log[600], 607, 'with its value';
}

# The receiver's class changes under the same site.
class Q is P { method sum2() { 100 } }
{
    my $u = fresh;
    my $v = U.new(p => Q.new(x => 1, y => 1));
    my $s = 0;
    for ^$N -> $i { $s += $i %% 2 ?? $u.pure(0) !! $v.pure(0) }
    is $s, $N / 2 * 107, 'two classes at one site';
}

# Values that leave the kernel's kinds.
{
    my $u = U.new(p => P.new(x => 3, y => 4));
    $u.pure($_) for ^$N;
    is U.new(p => P.new(x => 1.5, y => 2)).pure(1), 4.5, 'a Rat attribute';
    is U.new(p => P.new(x => 2 ** 70, y => 1)).pure(1), 2 ** 70 + 2, 'a big Int';
    is U.new(p => P.new(x => '7', y => 1)).pure(1), 9, 'a numeric string';
    throws-like { U.new(p => P.new(x => 'z', y => 1)).pure(1) }, X::Str::Numeric, 'a word';
}

# A method another class overrides later, and one a mixin replaces.
{
    my $u = fresh;
    $u.pure($_) for ^$N;
    role Loud { method sum2() { 1000 } }
    my $w = U.new(p => P.new(x => 3, y => 4) but Loud);
    is $w.pure(1), 1001, 'a mixin overrides the leaf';
    is $u.pure(1), 8, 'the plain object keeps it';
}

# Recursion through a body that also calls a leaf.
class Node {
    has $.v; has $.next;
    method val() { $!v + 0 }
    method depth-sum() { $!next.defined ?? self.val + $!next.depth-sum !! self.val }
}
{
    my $l;
    $l = Node.new(v => $_, next => $l) for ^300;
    my $r;
    $r = $l.depth-sum for ^20;
    is $r, (^300).sum, 'a recursive body with a leaf call';
}

# Threads reading through the same bodies.
{
    my $u = fresh;
    my @p = (^4).map: { start { my $s = 0; for ^$N -> $i { $s += $u.pure($i) }; $s } };
    is-deeply (await @p).unique.List, ((^$N).sum + 7 * $N,), 'from several threads';
}

# Bodies whose calls are all of small bodies, nested.
class Deep {
    has $.p; has $.hits is rw = 0; has $!own = 0;
    method l1($a) { $!p.sum2 + $a }
    method l2($a) { self.l1($a) + $!p.y }
    method l3($a) { self.l2($a) + self.l1($a) }
    method l4($a) { self.l3($a) + 1 }
    method l5($a) { self.l4($a) + self.l2($a) }
    method hit($a) { $!hits++; $a }
    method !low($a) { self.l1($a) }
    method late($a) { my $s = self.l2($a); $a > 600 ?? self.hit($a) + $s !! $s }
    method outer($a) { self.late($a) + self.l1(0) }
    method private-nested($a) { self!low($a) + self!low(1) }
    method keep($a) { my $s = self.l1($a); $!own = $!own + $s; $s }
    method own() { $!own }
    method set-then($a) { $!p.setx($a); $!p.y + $a }
}
sub deep(|c) { Deep.new(p => P.new(x => 3, y => 4, |c)) }
{
    my $d = deep;
    my ($s, $t, $u) = 0, 0, 0;
    for ^$N -> $i { $s += $d.l3($i); $t += $d.l5($i); $u += $d.private-nested($i) }
    is $s, 2 * (^$N).sum + 18 * $N, 'three deep';
    is $t, 3 * (^$N).sum + 30 * $N, 'five deep';
    is $u, (^$N).sum + 15 * $N, 'a private method that calls a small one';
}
{
    my $d = deep;
    my $s = 0;
    for ^$N -> $i { $s += $d.outer($i) }
    is $d.hits, $N - 601, 'a call with an effect, met late and nested, happens once per run';
    is $s, (^$N).sum + 18 * $N + (601 ..^ $N).sum, 'and the values around it';
}
{
    my $d = deep;
    my $s = 0;
    for ^$N -> $i { $s += $d.keep($i) }
    is $d.own, $s, 'a store after a small call';
    is $s, (^$N).sum + 7 * $N, 'and its value';
}
{
    my $d = deep;
    my $s = 0;
    for ^$N -> $i { $s += $d.set-then($i) }
    is $s, (^$N).sum + 4 * $N, 'a setter in the middle of a body';
    is $d.p.x, $N - 1, 'what it set';
    my $e = deep(y => 'z');
    throws-like { $e.set-then(9) }, X::Str::Numeric, 'a failure after the setter';
    is $e.p.x, 9, 'which has run';
}
{
    my $d = deep;
    $d.l4($_) for ^$N;
    # (Rakudo's call sites that ran before the wrap keep calling the original.)
    my $seen = 0;
    Deep.^find_method('l1').wrap(method (|c) { $seen++; callsame() });
    is $d.l4(1), 21, 'the value once a nested method is wrapped';
    is $seen, 2, 'the wrapper runs for each nested call';
}

# One call site whose receivers, arguments and declarations change after it
# has settled on a callee.
class A1 { method go($x) { "A1-$x.^name()" } ; method two() { 1 } }
class A2 { method go($x) { "A2-$x.^name()" } ; method two() { 2 } }
class Multi {
    multi method pick(Int $x) { 'int' }
    multi method pick(Str $x) { 'str' }
}
class Site {
    method run($o, $x) { $o.two + $x }
    method pick($o, $x) { my $r = $o.pick($x); $r }
}
{
    my $site = Site.new;
    my @o = A1.new, A2.new;
    my $s = 0;
    for ^$N -> $i { $s += $site.run(@o[$i < 600 ?? 0 !! $i % 2], 0) }
    is $s, 600 + 50 * 1 + 50 * 2, 'another class at the same site';
    is (^$N).map({ $site.pick(Multi, $_) }).unique.join, 'int', 'a multi settled on one candidate';
    is $site.pick(Multi, 'a'), 'str', 'another argument type picks the other';
    is $site.pick(Multi, 7), 'int', 'and back';
    is $site.run(A1.new but role { method two() { 10 } }, 1), 11, 'a role mixed in later';
}
