# Calls between compiled method bodies that run user code of their own
# (ADR-22989 D4): the callee starts on the caller's operands, and every way it
# can end has to look like a call's.
use Test;

plan 26;

my $N = 700;

class Acc {
    has @.log;
    has $.n is rw = 0;
    has &.cb = -> $x { $x + 1 };
    method step($x) { $!n = $!n + 1; &!cb($x) * 2 }
    method push-it($x) { @!log.push($x); $!n = @!log.elems; $x }
    method sum(@xs) { my $s = 0; for @xs -> $x { $s = $s + self.step($x) }; $s }
    method slow($x) { my $r = self.step($x); my %h = a => $r; my @k = %h.keys.sort; "$r@k[0]" }
    method late($x) { my $r = self.step($x); $x > 650 ?? "$r" ~ [~] 'a'..'c' !! $r }
    method boom($x) { my $r = self.step($x); die "boom $x" if $x == 660; $r }
    method ret($x) { for 1..5 -> $i { return $i if $i * 100 > $x }; self.step($x) }
    method typed($x --> Int) { my $r = self.step($x); $x == 660 ?? 'no' !! $r }
    method copy($x is copy) { $x = $x + self.step($x); $x }
    method who() { my $r = self.step(1); callframe(1).code.name }
    method fails($x) { my $r = self.step($x); $x == 660 ?? fail("soft $x") !! $r }
}

class Use {
    has $.a;
    has $!mine = 0;
    method step($x) { $!mine = $x; my $r = $!a.step($x); $r + $!mine }
    method sum(@xs) { my $t = $!a.sum(@xs); $t + 1 }
    method push-it($x) { my $r = $!a.push-it($x); $r + $!a.n }
    method slow($x) { my $r = $!a.slow($x); $r ~ '!' }
    method late($x) { my $r = $!a.late($x); "$r." }
    method boom($x) { my $r = $!a.boom($x); $r }
    method ret($x) { my $r = $!a.ret($x); $r + 1000 }
    method typed($x) { my $r = $!a.typed($x); $r }
    method copy($x) { my $r = $!a.copy($x); $r + $x }
    method caller-name() { my $r = $!a.who; $r }
    method fails($x) { my $r = $!a.fails($x); $r }
}
sub fresh(|c) { Use.new(a => Acc.new(|c)) }

{
    my $u = fresh;
    my $s = 0;
    for ^$N -> $i { $s += $u.step($i) }
    is $s, 3 * (^$N).sum + 2 * $N, 'a callee that calls a closure, after a store of the caller';
    is $u.a.n, $N, 'its store happens once per call';
}
{
    my $u = fresh;
    my @xs = 1, 2, 3;
    my $s = 0;
    for ^$N { $s += $u.sum(@xs) }
    is $s, 19 * $N, 'an array argument, and a loop of calls in the callee';
    is $u.a.n, 3 * $N, 'each of which ran once';
}
{
    my $u = fresh;
    my $s = 0;
    for ^$N -> $i { $s += $u.push-it($i) }
    is $s, (^$N).sum + (1..$N).sum, 'a push in the callee, then a read of its attribute';
    is $u.a.log.elems, $N, 'one push per call';
}
{
    my $u = fresh;
    my $r;
    for ^$N -> $i { $r = $u.slow($i) }
    is $r, ($N * 2) ~ 'a!', 'a callee the frame goes on with';
    is $u.a.n, $N, 'which does not start over';
}
{
    my $u = fresh;
    my $r;
    for ^$N -> $i { $r = $u.late($i); is $r, ($i + 1) * 2 ~ '.', 'before the callee changes its way' if $i == 649 }
    is $r, $N * 2 ~ 'abc.', 'a callee that stops only later on';
    is $u.a.n, $N, 'its work before the stop is kept';
}
{
    my $u = fresh;
    my $died;
    my $bt;
    for ^$N -> $i { try { $u.boom($i); CATCH { default { $died = .message; $bt = .backtrace.full } } } }
    is $died, 'boom 660', 'an error in the callee';
    ok $bt.contains('method boom'), 'with its frames';
    is $u.boom(1), 4, 'and the next call runs';
    my $r;
    for ^$N -> $i { $r = $u.ret($i % 600) }
    is $r, 1001, 'a return out of a loop in the callee';
}
{
    my $u = fresh;
    my $n = 0;
    for ^$N -> $i { try { $u.typed($i); CATCH { default { $n++ if $_ ~~ X::TypeCheck::Return } } } }
    is $n, 1, 'a result of the wrong type';
    is $u.copy(5), 22, 'an "is copy" parameter';
    my $s = 0;
    for ^$N -> $i { $s += $u.copy($i) }
    is $s, 4 * (^$N).sum + 2 * $N, 'which leaves the argument of the caller alone';
}
{
    my $u = fresh;
    my $r;
    $r = $u.caller-name for ^$N;
    is $r, 'caller-name', 'callframe in the callee sees the caller';
    my $f;
    for ^$N -> $i { my $v = $u.fails($i); $f = $v.exception.message if $v ~~ Failure; $v.so }
    is $f, 'soft 660', 'a Failure comes back as a value';
}

# A site whose callee is redispatched, overridden, wrapped or re-typed.
class Loud is Acc { method step($x) { my $r = callsame; $r + 100 } }
{
    my $u = fresh;
    my $v = Use.new(a => Loud.new);
    my ($s, $t) = 0, 0;
    for ^$N -> $i { $i %% 2 ?? ($s += $u.step(1)) !! ($t += $v.step(1)) }
    is $s, 5 * $N / 2, 'one class';
    is $t, 105 * $N / 2, 'and a subclass that calls the original, at the same site';
    $s = 0;
    for ^$N -> $i { $s += $u.step($i %% 2 ?? 1 !! 1.5) }
    is $s, $N / 2 * (5 + 6.5), 'two argument types at one site';
}

# Deep recursion through compiled bodies grows the stack as calls do.
class Rec {
    has &.f = -> $x { $x };
    method down($n) { my $k = &!f($n); $k == 0 ?? 0 !! 1 + self.down($k - 1) }
}
{
    my $r = Rec.new;
    $r.down(10) for ^$N;
    is $r.down(2000), 2000, 'two thousand calls deep';
}

# From several threads.
{
    my @p = (^4).map: { start { my $u = fresh; my $s = 0; for ^$N -> $i { $s += $u.step($i) }; $s } };
    is-deeply (await @p).unique.List, (3 * (^$N).sum + 2 * $N,), 'threads with objects of their own';
}

# Memory held by the arguments goes when the call ends.
class Big { has $.v; method twice($o) { my $r = $!v.go($o); $r } }
class Go { has &.f = { $_ }; method go($o) { my $r = &!f($o); $r } }
{
    my $b = Big.new(v => Go.new);
    my @a = [1, 2], [3, 4];
    my $last;
    $last = $b.twice(@a[$_ % 2]) for ^$N;
    $last[0] = 9;
    is-deeply @a.List, ([1, 2], [9, 4]), 'an Array goes through both calls as itself';
}
