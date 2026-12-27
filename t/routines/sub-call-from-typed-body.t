use Test;

# A typed body (`sub t(...) { u(...) }`) calling a sub that has none: the
# second and later calls go straight to the routine the first one found.

plan 39;

# Each call repeats, so that later ones take the remembered routine.
sub times3(&c) { my @r; @r.push(c()) for ^3; @r.join('|') }

sub arr($x) { my @l = $x, 1; @l.elems + $x }
sub calls-arr($n) { arr($n) }
is times3({ calls-arr(4) }), '6|6|6', 'a sub with an array';
is calls-arr(1) ~ calls-arr(2), '34', 'takes each call\'s argument';

sub typed(Int $x, Str $s = 'd') { my @l = $x; "$s@l[0]" }
sub calls-typed($n) { typed($n) }
is times3({ calls-typed(4) }), 'd4|d4|d4', 'a typed parameter and a default';
throws-like { calls-typed('no') }, X::TypeCheck::Binding::Parameter, 'the type is still checked';
is calls-typed(5), 'd5', 'and a good call works after it';

sub agg($x, @a = [1, 2]) { my @l = @a; @l.push($x); @l.elems }
sub calls-agg($n) { agg($n) }
is times3({ calls-agg(4) }), '3|3|3', 'an array default';

# Variables of the caller.
sub is-rw($x is rw) { my @l = 1; $x = $x + @l.elems; $x }
sub calls-rw($n is copy) { is-rw($n); is-rw($n); $n }
is times3({ calls-rw(1) }), '3|3|3', 'an `is rw` parameter writes the variable';
sub raw(\x) { my @l = x; x = 9; @l[0] }
sub calls-raw($n is copy) { raw($n); $n }
is times3({ calls-raw(1) }), '9|9|9', 'so does a sigilless one';
sub copy($x is copy) { my @l = 1; $x = 100; @l.elems }
sub calls-copy($n is copy) { copy($n); $n }
is times3({ calls-copy(1) }), '1|1|1', '`is copy` does not';
sub pushes(@a) { my @l = 1; @a.push(3); @a.elems }
sub calls-push() { my @m = 1, 2; pushes(@m); @m.elems }
is times3({ calls-push() }), '3|3|3', 'an array is shared';

# What the callee sees and does.
sub names() { my @l = 1; callframe(1).code.name }
sub calls-names() { names() }
is times3({ calls-names() }), 'calls-names|calls-names|calls-names', 'callframe names the caller';
sub returns($x) { my @l = 1; for @l { return $x if $x > 1 }; 'end' }
sub calls-returns($n) { returns($n) }
is times3({ calls-returns(2) }), '2|2|2', '`return` out of a loop';
is calls-returns(0), 'end', 'and the end of the body';
sub dies($x) { my @l = 1; die "no $x" if $x; 1 }
sub calls-dies($n) { dies($n) }
is calls-dies(0), 1, 'a body that does not die';
throws-like { calls-dies(3) }, X::AdHoc, message => 'no 3', 'one that does';
is calls-dies(0), 1, 'and again one that does not';
sub fails($x) { my @l = 1; fail "bad $x" }
sub calls-fails($n) { fails($n) }
ok calls-fails(1) ~~ Failure, 'a Failure comes back';
is (calls-fails(2) // 'undefined'), 'undefined', 'undefined';
sub listed($x) { my @l = $x, $x; @l }
sub calls-listed($n) { listed($n) }
is-deeply calls-listed(2), [2, 2], 'an array result';
nok calls-listed(2) === calls-listed(2), 'a new one per call';
sub ctx() { my @l = 1; wantnothing() }
sub wantnothing() { Nil }
sub calls-ctx() { ctx() }
is times3({ calls-ctx() // 'nil' }), 'nil|nil|nil', 'a Nil result';

# State and recursion.
sub counter() { state $n = 0; my @l = 1; $n += @l.elems; $n }
sub calls-counter() { counter() }
is times3({ calls-counter() }), '1|2|3', 'a `state` variable lives on';
sub down($n) { my @l = $n; $n ?? up-again(@l[0] - 1) !! 'bottom' }
sub up-again($n) { down($n) }
is up-again(20), 'bottom', 'mutual recursion';
my $outer = 1;
sub reads() { my @l = 1; $outer + @l.elems }
sub calls-reads() { reads() }
is calls-reads(), 2, 'a file variable';
$outer = 5;
is calls-reads(), 6, 'read anew';
sub writes($x) { my @l = 1; $outer = $x; @l.elems }
sub calls-writes($n) { writes($n); $outer }
is times3({ calls-writes(7) }), '7|7|7', 'a file variable the callee writes';

# Arguments the direct bind leaves to the general call.
sub one($x) { my @l = 1; "<$x>" }
sub calls-one($n) { one($n) }
is times3({ calls-one(1) }), '<1>|<1>|<1>', 'a plain argument';
is calls-one(1|2).^name, 'Junction', 'a junction is threaded over';
my $pair = (a => 1);
is calls-one($pair), "<a\t1>", 'a Pair in a variable is positional';
sub mu(Mu $x) { my @l = 1; $x.^name }
sub calls-mu(Mu $n) { mu($n) }
is calls-mu(Mu) ~ calls-mu(Mu), 'MuMu', 'Mu itself';

# The remembered routine is given up when the name means another one.
sub wrapped($x) { my @l = 1; "w$x" }
sub calls-wrapped($n) { wrapped($n) }
is times3({ calls-wrapped(1) }), 'w1|w1|w1', 'before a wrap';
my $h = &wrapped.wrap(-> $x { 'W' ~ callsame() });
is times3({ calls-wrapped(1) }), 'Ww1|Ww1|Ww1', 'a wrap is run';
&wrapped.unwrap($h);
is calls-wrapped(1), 'w1', 'and its removal seen';

# Multis, protos and same-named routines keep their dispatch.
multi pick(Int $x) { my @l = 1; 'Int' }
multi pick(Str $x) { my @l = 1; 'Str' }
sub calls-pick($n) { pick($n) }
is calls-pick(1) ~ calls-pick('a') ~ calls-pick(2), 'IntStrInt', 'a multi picks per call';
module A { our sub same($x) { my @l = 1; "A$x" }; our sub go($x) { same($x) } }
module B { our sub same($x) { my @l = 1; "B$x" }; our sub go($x) { same($x) } }
is times3({ A::go(1) ~ B::go(1) }), 'A1B1|A1B1|A1B1', 'two modules\' subs of one name';
{
    my sub local($x) { my @l = 1; "in$x" }
    sub calls-local($n) { local($n) }
    is times3({ calls-local(1) }), 'in1|in1|in1', 'a block\'s sub';
}
sub shout($x) { my @l = 1; note "" if $x > 100; warn 'careful'; 'after' }
sub calls-shout($n) { shout($n) }
is times3({ my $w = 0; my $r = do { CONTROL { when CX::Warn { $w++; .resume } }; calls-shout(1) }; $r ~ $w }),
    'after1|after1|after1', 'a resumed warning';
sub infix:<foo>($a, $b) { my @l = $a, $b; @l.elems ~ $a ~ $b }
is times3({ 1 foo 2 }), '212|212|212', 'a user operator';
is ([foo] 1, 2, 3), '22123', 'reduced';
