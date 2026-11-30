use Test;

# A JIT `SetLocal` to a simple, untyped, non-`state` scalar local whose
# chunk mirrors nothing into the env takes the lean store shim (#19537),
# which asks only the dynamic half of the scalar fast path. Every store the
# full path treats specially must still decline the lean path. The loops run
# well past the JIT threshold (100), and their bodies hold a `Str`, so they
# run as JIT code with helper calls rather than as an all-Int kernel.

plan 12;

sub plain-sum($n) {
    my $s = 0;
    for 1..$n -> $i { my $w = "abc"; $s += $w.chars }
    $s
}
is plain-sum(1000), 3000, 'a hot `+=` store accumulates';
is plain-sum(1000), 3000, 'and again on a later call';

sub plain-assign($n) {
    my $last = '';
    for 1..$n -> $i { my $w = "x" ~ $i; $last = $w }
    $last
}
is plain-assign(1000), 'x1000', 'a hot `=` store keeps the last value';

sub captured($n) {
    my $s = 0;
    my &peek = { $s };
    for 1..$n -> $i { my $w = "ab"; $s += $w.chars }
    peek()
}
is captured(1000), 2000, 'a closure over the target sees every store';

sub aliased($n) {
    my $s = 0;
    my $alias := $s;
    for 1..$n -> $i { my $w = "ab"; $s += $w.chars }
    $alias
}
is aliased(1000), 2000, 'a `:=` alias of the target sees every store';

sub with-state($n) {
    state $calls = 0;
    for 1..$n -> $i { my $w = "a"; $calls += $w.chars }
    $calls
}
with-state(500);
is with-state(500), 1000, 'a `state` target keeps its value across calls';

sub typed($n) {
    my Int $t = 0;
    for 1..$n -> $i { my $w = $i == $n ?? "oops" !! 1; $t = $w }
    $t
}
throws-like { typed(1000) }, X::TypeCheck::Assignment,
    'a typed target still type-checks a late bad value';

sub defaulted($n) {
    my $d is default(42) = 0;
    for 1..$n -> $i { my $w = "a"; $d = $i == $n ?? Nil !! $w }
    $d
}
is defaulted(1000), 42, 'a Nil store still yields the `is default` value';

sub readonly-param($p, $n) {
    for 1..$n -> $i { my $w = "a"; $p = $w if $i == $n }
}
throws-like { readonly-param(1, 1000) }, Exception, message => /readonly/,
    'a readonly parameter still refuses a late store';

sub proxied($n) {
    my $stored = 0;
    my $x := Proxy.new(FETCH => -> $ { $stored }, STORE => -> $, $v { $stored = $v * 2 });
    for 1..$n -> $i { my $w = "a"; $x = $w.chars }
    $stored
}
is proxied(1000), 2, 'a store through a Proxy still calls its STORE';

sub dynamic-read($n) {
    my $*acc = 0;
    for 1..$n -> $i { my $w = "ab"; $*acc += $w.chars }
    reader()
}
sub reader() { $*acc }
is dynamic-read(1000), 2000, 'a dynamic target is visible to callees';

sub by-name($n) {
    my $s = 0;
    for 1..$n -> $i { my $w = "ab"; $s += $w.chars }
    MY::<$s>
}
is by-name(1000), 2000, 'a target read back by name holds the last store';
