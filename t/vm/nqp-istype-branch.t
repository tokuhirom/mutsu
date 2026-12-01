use v6;
use Test;
use nqp;

# `if nqp::istype($local, Type)` compiles to `GetLocal; NqpIsTypeC;
# JumpIfFalse`, and the VM answers the three in one step when the site's
# cache holds the answer (`src/vm/vm_istype_branch.rs`). Every receiver shape
# below must branch exactly as the three ops do one at a time: plain locals,
# a `with`/`given` topic and a captured variable (both read through a cell),
# a bound hash element, a Proxy, an instance, a type object, Nil -- each
# asked repeatedly, so both the cache-filling first pass and the cached ones
# run.

plan 12;

sub classify($v) {
    my $x = $v;
    if    nqp::istype($x, Bool)        { 'Bool' }
    elsif nqp::istype($x, Int)         { 'Int' }
    elsif nqp::istype($x, Str)         { 'Str' }
    elsif nqp::istype($x, Rational)    { 'Rational' }
    elsif nqp::istype($x, Num)         { 'Num' }
    elsif nqp::istype($x, Associative) { 'Associative' }
    elsif nqp::istype($x, Positional)  { 'Positional' }
    else                               { 'other' }
}

my @values = True, 42, 'x', 3/4, 1.5e0, { a => 1 }, [1, 2], (1, 2), 2**70, Any, Int;
my $want = 'Bool Int Str Rational Num Associative Positional Positional Int other Int';
my @got;
@got = @values.map(&classify) for ^3;
is @got.join(' '), $want, 'a chain over a plain local, cached and uncached';

sub topic(\obj) {
    with obj {
        if    nqp::istype($_, Bool) { 'Bool' }
        elsif nqp::istype($_, Str)  { 'Str' }
        elsif nqp::istype($_, Int)  { 'Int' }
        else                        { 'other' }
    }
    else { 'undefined' }
}
my @t;
@t = (True, 'a', 7, 1.5, Str).map(&topic) for ^3;
is @t.join(' '), 'Bool Str Int other undefined', 'a `with` topic read through its cell';

my $captured = 'start';
my &probe = { nqp::istype($captured, Int) ?? 'Int' !! 'not' };
my @c;
for 'a', 1, 'b', 2 -> $v {
    $captured = $v;
    my $r;
    if nqp::istype($captured, Int) { $r = 'Int' } else { $r = 'not' }
    @c.push: $r ~ '/' ~ probe();
}
is @c.join(' '), 'not/not Int/Int not/not Int/Int', 'a captured variable sees each new value';

my %h = a => 1, b => 'two';
my @e;
for <a b a b> -> $k {
    my $e := %h{$k};
    if nqp::istype($e, Int) { @e.push: 'Int' } else { @e.push: 'other' }
}
is @e.join(' '), 'Int other Int other', 'a local bound to a hash element';

my $fetches = 0;
my $p := Proxy.new(FETCH => -> $ { $fetches++; 'fetched' }, STORE => -> $, $ { });
my @p;
for ^3 {
    if nqp::istype($p, Str) { @p.push: 'Str' } else { @p.push: 'other' }
}
is @p.join(' '), 'Str Str Str', 'a Proxy local is fetched';
ok $fetches >= 3, 'the Proxy FETCHes on every test';

class Point { }
role Tagged { }
class TPoint is Point does Tagged { }
my @o;
for Point.new, TPoint.new, Point, TPoint -> $o {
    my $v = $o;
    if    nqp::istype($v, Tagged) { @o.push: 'Tagged' }
    elsif nqp::istype($v, Point)  { @o.push: 'Point' }
    else                          { @o.push: 'other' }
}
is @o.join(' '), 'Point Tagged Point Tagged', 'instances and type objects';

# The taken branch leaves the stack below the condition as it was: the
# value under construction survives a failed test.
my @l;
for 1, 'x', 2 -> $v {
    my $x = $v;
    @l.push: 'v=' ~ (nqp::istype($x, Int) ?? 'int' !! 'str');
}
is @l.join(' '), 'v=int v=str v=int', 'an operand under the condition survives the branch';

# A type declared after the site has answered changes the registry
# generation; the site must not keep a stale answer.
sub is-cool($v) { my $x = $v; if nqp::istype($x, Cool) { 'Cool' } else { 'not' } }
my @g = is-cool(1), is-cool(1);
my $late = EVAL 'class LateCool is Cool { }; LateCool.new';
@g.push: is-cool($late), is-cool(1);
is @g.join(' '), 'Cool Cool Cool Cool', 'answers stay right across a registry change';

# The JIT's fast tier runs straight-line ops through the `step` and
# `step_run` shims, one op per call, and its generated code goes on to the
# next op itself. A `GetLocal` there must not answer the run after it: done
# once, the `NqpIsTypeC` then ran again on an empty stack ("Interpreter stack
# underflow in NqpOp").
my $program = q:to/END/;
    use nqp;
    sub classify($v) {
        my $x = $v;
        my $r;
        if    nqp::istype($x, Bool) { $r = 'B' }
        elsif nqp::istype($x, Int)  { $r = 'I' }
        elsif nqp::istype($x, Str)  { $r = 'S' }
        else                        { $r = '.' }
        $r
    }
    my @vals = True, 1, 'a', 1.5;
    my $s = '';
    for ^200 -> $i {
        my $x = @vals[$i % 4];
        if nqp::istype($x, Int) { $s ~= 'i' } elsif nqp::istype($x, Str) { $s ~= 's' } else { $s ~= '-' }
        $s ~= classify($x);
    }
    say $s.substr(0, 16), ' ', $s.chars;
    END
my %fast = %*ENV, MUTSU_JIT_FAST_TIER_OPS => '0', MUTSU_JIT_THRESHOLD => '1';
my $run = run($*EXECUTABLE, '-e', $program, :out, :err, :env(%fast));
my $out = $run.out.slurp(:close);
my $err = $run.err.slurp(:close);
is $run.exitcode, 0, 'the chain runs under the fast JIT tier';
is $err, '', 'without an error';
is $out, "iBiIsS-.iBiIsS-. 400\n", 'and branches as the interpreter does';
