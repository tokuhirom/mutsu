use Test;

# A `my sub` called with plain positional arguments runs on the operand stack
# (`vm_frame_lexical_front`). Every shape the front leaves to the ordinary
# call, and every effect the callee has on its caller, must be the same.

plan 24;

sub plain() {
    my sub f($a, $b) { $a - $b }
    my $sum = 0;
    $sum += f($_, 1) for ^50;
    $sum
}
is plain(), 1175, 'plain positional arguments, in order';

sub captured() {
    my $n = 0;
    my sub bump($by) { $n += $by; $n }
    bump(2) for ^50;
    $n
}
is captured(), 100, 'a write to a captured variable reaches the caller';

sub by-rw() {
    my $n = 0;
    my int $i = 0;
    my sub bump($x is rw) { $x++ }
    while $i < 50 { bump($n); $i++ }
    $n
}
is by-rw(), 50, 'an is rw parameter writes the caller variable';

sub raw-param() {
    my $n = 0;
    my sub bump(\x) { x++ }
    bump($n) for ^50;
    $n
}
is raw-param(), 50, 'a sigilless parameter is the caller variable';

sub copy-param() {
    my $n = 5;
    my sub f($x is copy) { $x++; $x }
    my $r;
    $r = f($n) for ^50;
    "$n $r"
}
is copy-param(), '5 6', 'an is copy parameter is not';

sub junctions() {
    my sub f(Int $x) { $x == 2 }
    my @r;
    @r.push: so f($_ %% 2 ?? any(1, 2) !! 3) for ^6;
    @r
}
is-deeply junctions(), [True, False, True, False, True, False], 'a junction threads';

sub proxied() {
    my $fetched = 0;
    my sub f($x) { $x + 1 }
    my $p := Proxy.new(FETCH => -> $ { $fetched++; 41 }, STORE => -> $, $ { });
    my $r;
    $r = f($p) for ^3;
    $r
}
is proxied(), 42, 'a Proxy argument is fetched';

sub slips() {
    my sub f($a, $b) { "$a$b" }
    my @a = 1, 2;
    my $r;
    $r = f(|@a) for ^5;
    $r
}
is slips(), '12', 'a slip spreads';

sub pairs() {
    my sub f($a, :$k = 0) { "{$a.raku} $k" }
    my $r;
    $r = f((x => 1)) for ^5;
    $r ~ ' ' ~ f(1, k => 3)
}
is pairs(), ':x(1) 0 1 3', 'a parenthesized Pair is positional, a bare one named';

sub defaults() {
    my sub f($a, $b = $a * 2) { "$a $b" }
    my @r;
    @r.push: f($_), f($_, 0) for 1 .. 3;
    @r.join(',')
}
is defaults(), '1 2,1 0,2 4,2 0,3 6,3 0', 'an omitted parameter takes its default';

sub arrays() {
    my @a;
    my sub add(@x, $v) { @x.push: $v }
    add(@a, $_) for ^5;
    @a.elems
}
is arrays(), 5, 'an array argument is the caller array';

sub scalar-array() {
    my @a = 1, 2, 3;
    my sub f($x) { $x.push: 4; $x.elems }
    my $r;
    $r = f(@a) for ^3;
    "$r {@a.elems}"
}
is scalar-array(), '6 6', 'an array bound to a scalar parameter is shared';

sub too-many() {
    my sub f($a) { $a }
    my &g = &f;
    my $n = 0;
    for ^5 { try { g(1, 2); CATCH { default { $n++ } } } }
    $n
}
is too-many(), 5, 'a surplus argument dies';

sub typed() {
    my sub f(Int:D $a) { $a }
    my @v = 1, 'x', 2, Int, 3;
    my $died = 0;
    for @v -> $v { f($v); CATCH { when X::TypeCheck::Binding | X::Parameter::InvalidConcreteness { $died++ } } }
    my $all = 0;
    for @v -> $v { $all++ if try f($v).defined }
    $all
}
is typed(), 3, 'a wrong type dies and the next call works';

sub wrapped() {
    my sub f($x) { $x }
    my @r;
    @r.push: f(1) for ^3;
    my $h = &f.wrap(-> $x { 10 * callsame() });
    @r.push: f(1);
    $h.restore;
    @r.push: f(1);
    @r.join(' ')
}
is wrapped(), '1 1 1 10 1', 'a wrap added between calls runs, and stops after restore';

sub recursive($n) {
    my sub down($k) { $k == 0 ?? $n !! down($k - 1) }
    down(20)
}
is recursive(7), 7, 'a recursive my sub sees its own activation';
is (recursive($_) for ^5).join(' '), '0 1 2 3 4', 'each activation has its own captures';

sub nested() {
    my $log = '';
    my sub inner($x) { $log ~= $x; $x }
    my sub outer($x) { inner($x) ~ inner($x) }
    my $r = '';
    $r ~= outer($_) for <a b>;
    "$r $log"
}
is nested(), 'aabb aabb', 'a my sub calls a sibling';

sub returns() {
    my sub f($x --> Int) { return $x if $x > 2; 0 }
    (f($_) for ^5).join(' ')
}
is returns(), '0 0 0 3 4', 'return leaves the my sub only';

sub bad-return() {
    my sub f($x --> Int) { $x }
    my $r = 0;
    for 1, 'a', 2 -> $v { $r++ if try { f($v); True } }
    $r
}
is bad-return(), 2, 'the return type is checked';

sub in-while($s) {
    my int $len = $s.chars;
    my sub word(Str $c) { $c ge 'a' && $c le 'z' }
    my int $p = 0;
    $p++ while $p < $len && word($s.substr($p, 1));
    $p
}
is in-while('hello world'), 5, 'a predicate in a loop condition';
is in-while('hello'), 5, 'and at the end of the text';

sub threads() {
    my sub f($x) { $x * 2 }
    (await (^4).map: -> $k { start { my $s = 0; $s += f($k) for ^50; $s } }).sum
}
is threads(), 600, 'called from several threads';

sub lvalue() {
    my $n = 1;
    my sub f($x) is rw { $n }
    f(1) = 5;
    $n
}
is lvalue(), 5, 'an rw my sub is assignable';
