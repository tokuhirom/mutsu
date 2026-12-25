use Test;

# A block that calls routines by name: which routine and which variables the
# call reaches, whoever calls the block (#23854).

plan 48;

sub add($a, $b) { $a + $b }
sub bump($a is rw) { $a = $a + 1 }
sub raw-set(\a, $v) { a = $v }
sub push-to(@a, $v) { @a.push($v); @a.elems }
sub named(:$x, :$y = 1) { $x * $y }
sub slurp(*@a, *%h) { @a.elems ~ ':' ~ %h.keys.sort.join(',') }
proto sub fam(|) {*}
multi sub fam(Int $a, :$k = 0) { "int$a/$k" }
multi sub fam(Str $a, :$k = 0) { "str$a/$k" }
sub call(&c, |c) { c(|c) }
sub twice(&c, $v) { c($v); c($v) }

{
    my $o = 3;
    my &f = -> $x { my $u = $x * 2; add($u, $o) };
    is twice(&f, 2), 7, 'a plain sub, its own and a captured variable';
    is f(4), 11, 'called directly';
    my &g = -> $x { bump($o); $o + $x };
    is twice(&g, 0), 5, 'an is rw parameter writes the captured variable';
    is $o, 5, 'which the scope around the block sees';
    my &h = -> $x { my $u = $x; bump($u); bump($u); $u };
    is twice(&h, 1), 3, 'and a variable of the block';
    my &r = -> $x { my $u = 0; raw-set($u, $x); $u };
    is twice(&r, 8), 8, 'a raw parameter writes one';
    my &p = -> $x { bump($x) };
    dies-ok { p(1) }, 'a parameter of the block is not writable';
    is twice(&f, 2), 9, 'the captured value is the current one';
}
{
    my @k = 1, 2;
    my &f = -> $x { push-to(@k, $x) };
    is twice(&f, 9), 4, 'a captured array';
    is-deeply @k, [1, 2, 9, 9], 'is the array itself';
    my %h = a => 1;
    my &g = -> $x { slurp($x, |@k, |%h, b => $x) };
    is twice(&g, 0), '5:a,b', 'slips and names';
    my &n = -> $x { my $y = 3; named(:$x, :$y) };
    is twice(&n, 2), 6, 'named arguments from variables';
    my &m = -> $x { named(x => $x) };
    is twice(&m, 2), 2, 'and a default';
    my &q = -> $x { my $k = 7; fam($x, :$k) };
    is twice(&q, 1), 'int1/7', 'a multi with a named argument';
    is twice(&q, 'a'), 'stra/7', 'the other candidate at the same call';
    dies-ok { q(1.5) }, 'no candidate';
}
{
    my $v = 'mine';
    my @w = 'mine',;
    sub show($s) { $s }
    sub first-of(@s) { @s[0] }
    my &f = -> $x { show($v) ~ $x };
    my &g = -> $x { first-of(@w) ~ $x };
    sub other(&c) { my $v = 'other'; my @w = 'other',; my $x = 'z'; c(1) }
    is other(&f), 'mine1', 'the caller has a variable of the same name';
    is other(&g), 'mine1', 'and an array';
    is other(&f), 'mine1', 'called again';
    my &w = -> $x { raw-set($v, $x); $v };
    sub other2(&c) { my $v = 'other'; c(5); $v }
    is other2(&w), 'other', "a write leaves the caller's alone";
    is $v, 5, 'and reaches the captured one';
}
{
    sub local-name { 'outer' }
    my &f = -> $x { local-name() ~ $x };
    sub other(&c) { sub local-name { 'inner' }; local-name() ~ c(1) }
    is other(&f), 'innerouter1', 'the caller has a sub of the same name';
    sub other2(&c) { my &local-name = { 'var' }; c(2) }
    is other2(&f), 'outer2', 'or a code variable';
    my &add = -> $a, $b { "mine$a$b" };
    my &g = -> $x { add($x, 1) };
    is twice(&g, 3), 'mine31', 'a code variable around the block hides the sub';
}
{
    my @blocks = (^3).map(-> $i { -> $x { my $u = $x + 1; add($u, $i) } });
    is @blocks.map({ $_(10) }).join(','), '11,12,13', 'each block has its own captured value';
    is @blocks[2](10), 13, 'out of order';
    is @blocks[0](10), 11, 'and back';
    my @made;
    for 1 .. 3 -> $n { my $s = $n; @made.push: -> $x { bump($s); add($s, $x) } }
    is @made[0](0), 2, 'a loop variable';
    is @made[0](0), 3, 'keeps what a call wrote';
    is @made[1](0), 3, 'apart from its neighbour';
}
{
    my $depth = 0;
    my &rec;
    sub down(&c, $n) { $n > 0 ?? c($n - 1) + 1 !! 0 }
    &rec = -> $n { my $m = $n; down(&rec, $m) };
    is rec(5), 5, 'recursion through a sub';
    sub thrower($x) { die "no $x" }
    my &t = -> $x { my $u = $x; thrower($u) };
    is (try t(4)) // $!.message, 'no 4', 'an exception passes through';
    is t2(3), 'caught 3', 'and is caught around it';
    sub t2($x) { t($x); CATCH { default { return "caught $x" } } }
    sub ret($x) { return $x if $x > 1; 'small' }
    my &b = -> $x { ret($x) };
    is twice(&b, 5), 5, 'a routine that returns early';
    is b(0), 'small', 'or falls through';
    sub failing($x) { fail "f$x" }
    my &u = -> $x { failing($x) };
    ok u(1) ~~ Failure, 'a Failure comes back as the value';
    sub ctx { $*D // 'none' }
    my &d = -> $x { ctx() ~ $x };
    sub with-d(&c) { my $*D = 'dyn'; c(1) }
    is with-d(&d), 'dyn1', 'a dynamic variable of the caller';
    is d(1), 'none1', 'absent without one';
}
{
    my &f = -> $x { add($x, 1) };
    is f(any(1, 2)).gist, any(2, 3).gist, 'a Junction threads through the call';
    is (1, 2, 3).map(&f).join(','), '2,3,4', 'as a mapper';
    is (3, 1, 2).sort(-> $x { add($x, 0) }).join, '123', 'as a sort key';
    my $h = &add.wrap(-> $a, $b { callsame() * 10 });
    is f(1), 20, 'a wrapped sub';
    &add.unwrap($h);
    is f(1), 2, 'unwrapped again';
    sub typed(Int $x) { $x }
    my &e = -> $x { my $s = $x; typed($s) };
    is e(3), 3, 'a typed parameter';
    throws-like { e('q') }, X::TypeCheck::Binding, 'refuses another type';
    is e(4), 4, 'and the block works afterwards';
}
{
    sub above($x) { callframe(2).line + $x }
    my &f = -> $x { above($x) };
    my @lines = (^2).map: { f(0) };
    is @lines[1], $?LINE - 1, 'callframe counts the block';
    my &g = { my sub mine($x) { callframe(2).line + $x }; -> $x { mine($x) } }();
    my @more = (^2).map: { g(0) };
    is @more[1], $?LINE - 1, "and around the block's own routine";
}
