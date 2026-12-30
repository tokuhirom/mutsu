# Small methods inlined into their caller's native code (ADR-22989 N4): what
# the call sees must stay what a call sees.
use Test;

plan 34;

my $N = 2200;

class P {
    has $.w is rw = 3;
    has Int $.i is rw = 4;
    has $.name = 'pn';
    has $.next;
    method add($x) { $!w + $x }
    method addi(Int $x --> Int) { $!i + $x }
    method get() { $!w }
    method label() { $!name }
    method loc($x) { my $y = $x * 2; $y + $!w }
    method cond($x) { $x > 2 ?? $!w !! $x }
    method ret($x) { return $x if $x > 2; $!w }
    method both($o) { $!w < $o.w }
    method pass($o) { $o }
    method me() { self }
    method set($x) { $!w = $x }
    method set-me($x) { $!w = $x; self }
    method seti($x) { $!i = $x }
    method nil() { Nil }
    method neg(--> Bool) { !($!w > 2) }
    method !p($x) { $!w * $x }

    method t-add($a) { self.add(1) + self.add($a) }
    method t-addi($a) { self.addi(1) + self.addi($a) }
    method t-get($a) { self.get + self.get + $a }
    method t-label($a) { self.label }
    method t-loc($a) { self.loc($a) - self.loc(1) }
    method t-cond($a) { self.cond(1) + self.cond($a) }
    method t-ret($a) { self.ret(1) + self.ret($a) }
    method t-both($a) { self.both($a) }
    method t-pass($a) { self.pass($a).w }
    method t-me($a) { self.me.me.add($a) }
    method t-set($a) { self.set($a); self.get + self.set($a + 1) }
    method t-set-me($a) { self.set-me($a).get }
    method t-seti($a) { self.seti($a); $!i }
    method t-own($a) { $!w = $a; self.get }
    method t-nil($a) { self.nil }
    method t-neg($a) { self.neg }
    method t-priv($a) { self!p($a) + self!p(2) }
    method t-accessor($a) { self.w + $!next.w + $a }
}

sub fresh() { P.new(next => P.new(w => 10)) }

# The last of $N calls, by which the caller is native code.
sub warm($o, $name, $arg) { my $r; $r = $o."$name"($arg) for ^$N; $r }

is warm(fresh, 't-add', 5), 12, 'arguments';
is warm(fresh, 't-add', 1.5e0), 8.5e0, 'a Num argument';
is warm(fresh, 't-add', 1/2), 7.5, 'a Rat argument';
is warm(fresh, 't-addi', 5), 14, 'typed parameter and result';
is warm(fresh, 't-get', 1), 7, 'no arguments';
is warm(fresh, 't-label', 1), 'pn', 'a string attribute';
is warm(fresh, 't-loc', 7), 12, 'a variable of the callee';
is warm(fresh, 't-cond', 5), 4, 'both ways of a conditional';
is warm(fresh, 't-ret', 5), 8, 'an early return';
is warm(fresh, 't-both', P.new(w => 4)), True, 'an object argument';
is warm(fresh, 't-pass', P.new(w => 44)), 44, 'an argument handed back';
is warm(fresh, 't-me', 2), 5, 'self handed back';
is warm(fresh, 't-set', 8), 17, 'setters between reads';
is warm(fresh, 't-set-me', 6), 6, 'a setter that returns self';
is warm(fresh, 't-seti', 6), 6, 'a typed setter';
is warm(fresh, 't-own', 9), 9, "the caller's own store is seen";
{
    my $o = fresh;
    warm($o, 't-nil', 1);
    ok $o.t-nil(1) === Nil, 'Nil';
}
is warm(fresh, 't-neg', 1), False, 'a checked Bool result';
is warm(fresh, 't-priv', 3), 15, 'private methods';
is warm(fresh, 't-accessor', 3), 16, 'generated accessors';

# A check that fails where the call was inlined.
{
    my $o = fresh;
    warm($o, 't-add', 5);
    is $o.t-add('4'), 11, 'an argument of another type';
    is $o.t-add(2 ** 47), 2 ** 47 + 7, 'an Int too large for a register';
    $o.w = 2 ** 62;
    is $o.t-add(2 ** 62), 3 * 2 ** 62 + 1, 'a large attribute';
    $o.w = 'x';
    dies-ok { $o.t-add(1) }, 'an attribute that is no number';
}
{
    my $o = fresh;
    warm($o, 't-addi', 5);
    throws-like { $o.t-addi('a') }, X::TypeCheck::Binding, 'a parameter type error';
    warm($o, 't-seti', 5);
    dies-ok { $o.t-seti('a') }, 'an attribute type error';
    is $o.i, 5, 'the attribute keeps its value';
}

# Another class at the same site.
{
    class Q is P {
        method add($x) { 100 }
        method get() { 1 }
    }
    my $o = fresh;
    warm($o, 't-add', 5);
    is Q.new.t-add(5), 200, 'a subclass overrides the callee';
    is $o.t-add(5), 12, 'the class itself does not change';
    is ($o but role { method get() { 50 } }).t-get(1), 101, 'a role mixed in';
}

# The method changes after it was inlined. (rakudo's own inlining misses the
# wrapper here; called before that, it answers 120 too.)
{
    class R {
        has $.w = 3;
        method add($x) { $!w + $x }
        method t($a) { self.add(1) + self.add($a) }
    }
    my $o = R.new;
    warm($o, 't', 5);
    my $h = R.^find_method('add').wrap(method ($x) { callsame() * 10 });
    is $o.t(5), 120, 'a wrapped callee';
    R.^find_method('add').unwrap($h);
    is $o.t(5), 12, 'and unwrapped';
}

# The calls above are inlined for certain only if these are.
{
    my $code = q:to/CODE/;
        class A {
            has $.w = 3;
            method add($x) { $!w + $x }
            method set($x) { $!w = $x }
            method pick($x) { $x > 2 ?? $!w !! $x }
            method t($a) { self.set(3); self.add($a) + self.pick(1) + self.pick(5) }
        }
        my $o = A.new; my $r;
        $r = $o.t(4) for ^3000;
        print $r;
        CODE
    my %env = %*ENV;
    %env{$_}:delete for %env.keys.grep(*.starts-with('MUTSU_SPEC_'));
    %env<MUTSU_VM_STATS> = '1';
    my $proc = run($*EXECUTABLE, '-e', $code, :out, :err, :%env);
    is $proc.out.slurp(:close), 11, 'the result';
    like $proc.err.slurp(:close), /'inlined=4'/, 'four calls are inlined';
}
