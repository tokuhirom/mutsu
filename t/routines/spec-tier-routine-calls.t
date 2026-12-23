# Calls of a sub by name, pure built-ins, `while` loops and Rat comparison in a
# sub's compiled body (ADR-23196 C1), and a body that stops around each.
#
# No `use Test`: its source mentions `CALLER`, which keeps every routine that
# calls another one on the frame (`static_outer_latch`).

my $done = 0;
sub check(Mu $ok, Str $what) {
    $done++;
    say $ok ?? "ok $done - $what" !! "not ok $done - $what";
}
sub is(Mu $got, Mu $want, Str $what) {
    check($got eqv $want || ($got ~~ Numeric && $want ~~ Numeric && $got == $want), $what);
    note "# got $got.raku(), expected $want.raku()" unless $got eqv $want || $got == $want;
}
sub dies(&code, Str $message, Str $what) {
    my $got = '';
    { code(); CATCH { default { $got = .message } } }
    check($got.contains($message), $what);
}
say '1..38';

constant WARM = 260;

# --- calls -------------------------------------------------------------

sub inc(Int $n) { my $r = $n + 1; if $r > 1000 { return -1 }; $r }
sub twice(Int $n) { my $a = inc($n); my $b = inc($a); $a + $b }
my $t = 0;
$t += twice($_) for ^WARM;
is $t, (^WARM).map({ 2 * $_ + 3 }).sum, 'a sub calls a sub';
is twice(1000), -1 + 0, 'the callee returns early';

sub total(@a, Int $k) { my $n = @a.elems; $n * $k }
sub via(@a, Int $k) { my $r = total(@a, $k); $r + 1 }
my @arr = 1, 2, 3;
$t = 0;
$t += via(@arr, $_) for ^WARM;
is $t, (^WARM).map({ 3 * $_ + 1 }).sum, 'an array argument goes by value';

sub bump($x is rw) { $x = $x + 1; $x }
sub with-rw(Int $n) { my $v = $n; bump($v); my $w = $v * 2; $w }
$t = 0;
$t += with-rw($_) for ^WARM;
is $t, (^WARM).map({ 2 * $_ + 2 }).sum, 'an `is rw` callee writes the variable';

sub push-to(@a, $v) { @a.push($v); @a.elems }
sub grow(Int $n) { my @l = 1, 2; my $c = push-to(@l, $n); $c + @l.elems }
$t = 0;
$t += grow($_) for ^WARM;
is $t, WARM * 6, 'the callee changes the array it got';

sub down(Int $n) { if $n <= 0 { return 0 }; my $r = down($n - 1); $r + 1 }
down(10) for ^WARM;
is down(200), 200, 'recursion';

sub boom(Int $n) { if $n == 7777 { die "boom $n" }; my $r = $n + 1; $r }
sub calls-boom(Int $n) { my $x = $n; my $r = boom($x); $r * 2 }
calls-boom($_) for ^WARM;
dies { calls-boom(7777) }, 'boom 7777', 'the callee dies';
is calls-boom(3), 8, 'and the next call runs';

sub id($x) { $x }
sub wraps(Int $n) { my $r = id($n); $r + 1 }
wraps($_) for ^WARM;
is wraps(4), 5, 'a callee that returns its parameter';
sub tail-id(Int $n) { my $k = $n + 1; return id($k) }
tail-id($_) for ^WARM;
is tail-id(4), 5, 'returned at once';
dies { tail-id(4) = 3 }, 'Cannot', 'and still no container';

multi sub kind(Int $x) { my $r = $x + 1; "i$r" }
multi sub kind(Str $x) { "s$x" }
sub ask($x) { my $k = kind($x); $k ~ '.' }
ask(1) for ^WARM;
is ask('q'), 'sq.', 'a multi callee, another candidate';
is ask(2), 'i3.', 'the first one again';

sub opt(Int $a, Int $b = 5) { my $s = $a * $b; $s + 1 }
sub uses-opt(Int $n) { my $r = opt($n); my $q = opt($n, 2); $r - $q }
$t = 0;
$t += uses-opt($_) for ^WARM;
is $t, (^WARM).map({ 3 * $_ }).sum, 'a default fills an omitted argument';

sub junc-in(Int $n) { my $j = $n | 3; my $r = is-three($j); ?$r }
sub is-three($x) { my $y = $x; $y == 3 }
junc-in($_) for ^WARM;
check junc-in(1), 'a junction argument threads';

class Counter { has $.n = 0; method go(Int $k) { my $r = inc($k); $!n = $r; $!n } }
my $c = Counter.new;
$c.go($_) for ^WARM;
is $c.go(41), 42, 'a method calls a sub';
is $c.n, 42, 'and stores its result';

my $seen = 0;
sub outer-write(Int $n) { $seen = $seen + $n; $n }
sub writes(Int $n) { my $v = outer-write($n); $v + $seen }
$seen = 0;
writes(1) for ^WARM;
is $seen, WARM, 'the callee writes an outer variable';
is writes(1), WARM + 2, 'which the caller then reads';

# --- pure built-ins ------------------------------------------------------

sub clamp($v, $lo) { my $m = max($lo, $v); my $k = min($m, 10); $k }
clamp($_, 3) for ^WARM;
is clamp(1, 3), 3, 'max';
is clamp(50, 3), 10, 'min';
is clamp(3.5, 3), 3.5, 'of a Rat';
is clamp(4e0, 3), 4e0, 'of a Num';
is clamp('5', 3), 10, 'of a Str, which compares as one';
sub root($x) { my $a = abs($x); my $r = sqrt($a); $r + 0 }
root($_) for ^WARM;
is root(-16), 4e0, 'abs and sqrt';
{
    sub floor($x) { "mine $x" }
    sub uses-floor($x) { my $f = floor($x); $f }
    uses-floor(1.5) for ^WARM;
    is uses-floor(2.5), 'mine 2.5', 'a routine of the program hides a built-in';
}

# --- while ---------------------------------------------------------------

sub span(@k, $x) {
    my $low = 0;
    my $high = @k.elems - 1;
    while $high - $low > 1 {
        my $mid = ($low + $high) div 2;
        if $x < @k[$mid] { $high = $mid } else { $low = $mid }
    }
    $low
}
my @k = 0, 0.25, 0.5, 0.75, 1, 1.25, 1.5;
span(@k, 0.6) for ^WARM;
is (0.1, 0.3, 0.6, 0.8, 1.1, 1.4).map({ span(@k, $_) }).join(' '), '0 1 2 3 4 5',
    'a binary search over Rats';

sub odd-sum(Int $n) {
    my $i = 0; my $s = 0;
    while $i < $n {
        $i = $i + 1;
        next if $i %% 2;
        last if $i > 20;
        $s = $s + $i;
    }
    "$i/$s"
}
odd-sum(9) for ^WARM;
is odd-sum(9), '9/25', 'next in a while loop';
is odd-sum(99), '21/100', 'last in a while loop';
is odd-sum(0), '0/0', 'a loop that never runs';

sub sum-to(Int $n) { my $i = 0; my $s = 0; while $i < $n { $s = $s + $i; $i = $i + 1 }; $s }
sum-to(5) for ^WARM;
is sum-to(1000), 499500, 'a long loop';
is (31, 32, 33, 34).map({ sum-to($_) }).join(' '), '465 496 528 561', 'around the kernel threshold';

sub stops(Int $n) {
    my $i = 0; my @out;
    while $i < $n { my $v = $i * 2; @out.push("v$v"); $i = $i + 1 }
    @out.join(',')
}
stops(3) for ^WARM;
is stops(4), 'v0,v2,v4,v6', 'a stop inside the body continues its iteration';

sub call-in-cond(Int $n) { my $i = 0; while inc($i) < $n { $i = $i + 1 }; $i }
call-in-cond(5) for ^WARM;
is call-in-cond(9), 8, 'a condition that calls';

sub until-loop(Int $n) { my $i = 0; until $i >= $n { $i = $i + 3 }; $i }
until-loop(5) for ^WARM;
is until-loop(10), 12, 'until';

sub for-long(Int $n) { my $s = 0; for ^$n -> $i { $s = $s + $i * 2 }; $s }
for-long(4) for ^WARM;
is for-long(5000), 24995000, 'a long counted loop';
is for-long(4), 12, 'and a short one after it';

sub cmp-rat($a, $b) { my $n = 0; $n = $n + 1 if $a < $b; $n = $n + 2 if $a == $b; $n = $n + 4 if $a >= $b; $n }
cmp-rat(0.5, 1) for ^WARM;
is (cmp-rat(0.5, 0.25), cmp-rat(0.5, 0.5), cmp-rat(1, 1.0), cmp-rat(0.1, 1)).join(' '),
    '4 6 6 1', 'Rat comparison';
