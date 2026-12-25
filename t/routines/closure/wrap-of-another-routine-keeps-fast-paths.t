use v6;
use Test;

# ADR-23783 D2: a `.wrap` of one routine must not change what calls of other
# routines do, and a call of the wrapped routine must reach the wrapper however
# hot, compiled or inlined the calling code already is.

plan 22;

sub add($a, $b)    { $a + $b }
sub fact($n)       { $n <= 1 ?? 1 !! $n * fact($n - 1) }
sub loops($n)      { my $s = 0; for ^$n -> $i { $s += add($i, 1) }; $s }
sub through($x)    { add($x, 10) }
sub natives($n)    { my $s = 0; for ^$n -> $i { $s += abs(-$i) }; $s }
sub biggest($a, $b) { max($a, $b) }
sub other($x)      { $x }
class Counter {
    has $.start = 5;
    has $.top;
    submethod TWEAK { $!top = max($!start, 3) }
    method inner($n) { $n + $!start }
    method outer($n) { self.inner($n) * 2 }
    method later($n) { self.inner($n) * 2 }
}
my $c = Counter.new;

sub warm { loops(3000); fact(10) for ^300; through($_) for ^300; natives(3000); $c.outer($_) for ^300; biggest($_, 3) for ^300 }
warm;

# A wrap of an unrelated routine.
&other.wrap(-> $x { callsame() + 1000 });
warm;
is other(1), 1001, 'the wrapped routine runs its wrapper';
is loops(100), 5050, 'a loop calling another sub';
is fact(10), 3628800, 'a recursive sub';
is through(1), 11, 'a sub calling a sub';
is natives(100), 4950, 'a loop calling a core routine';
is $c.outer(1), 12, 'a method calling a method';

# A wrap of a routine that hot code calls.
my $h = &add.wrap(-> $a, $b { callsame() + 100 });
is add(1, 2), 103, 'a direct call reaches the wrapper';
is loops(100), 5050 + 100 * 100, 'a compiled loop reaches the wrapper';
is through(1), 111, 'a compiled body reaches the wrapper';
&add.unwrap($h);
warm;
is loops(100), 5050, 'a compiled loop after the unwrap';
is through(1), 11, 'a compiled body after the unwrap';

# A recursive routine: each level goes through the wrapper.
my $levels = 0;
$h = &fact.wrap(-> $n { $levels++; callsame });
is fact(10), 3628800, 'a wrapped recursive sub';
is $levels, 10, '... runs its wrapper at every level';
&fact.unwrap($h);

# Core routines, called by name and computed in place.
$h = &abs.wrap(-> $x { callsame() + 1 });
is natives(100), 4950 + 100, 'a loop reaches a wrapped core routine';
&abs.unwrap($h);
is natives(100), 4950, '... and the plain one after the unwrap';

# Other names of a wrapped routine.
sub original($x) { $x }
my &alias = &original;
our &package-alias = &original;
constant &constant-alias = &original;
sub call-alias($x) { alias($x) }
call-alias($_) for ^300;
&original.wrap(-> $x { callsame() + 1 });
is original(1), 2, 'a wrapped routine by its own name';
is alias(1), 2, '... by a variable';
is call-alias(1), 2, '... by a variable in a hot sub';
is package-alias(1), 2, '... by a package variable';
is constant-alias(1), 2, '... by a constant';

# A wrapped method reached from another method, at a call site that has not run
# yet: rakudo keeps the unwrapped method at a site that is already hot.
Counter.^find_method('inner').wrap(method ($n) { callsame() + 100 });
is $c.inner(1), 106, 'a wrapped method';
is $c.later(1), 212, '... called by another method';
