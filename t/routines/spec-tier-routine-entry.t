use Test;

# Subs and multi candidates run in the specializing tier once their type
# feedback has settled (ADR-23196 C1). Every routine here is called often
# enough to get there, then called again in ways the compiled body must hand
# back to the frame.

plan 46;

class Box {
    has $.x;
    has $.seen = 0;
    method plus($d) { $!x + $d }
    method note-it() { $!seen++; self }
    method boom() { die "boom" }
}
my $box = Box.new(x => 5);

sub warm(&code) { my $r; $r = code($_) for ^300; $r }

# --- plain results ---------------------------------------------------------
sub poly($p, Int $k) {
    my $a = $p.x + $k;
    return 0 if $a < 0;
    return $a * 2;
}
is warm({ poly($box, $_) }), 608, 'untyped and Int parameters, a my and an early return';
is poly($box, -9), 0, 'the early return';

sub pick(@k, UInt:D $i) { return @k[$i] }
my @l = 3, 4, 5;
is warm({ pick(@l, $_ % 3) }), 5, 'an @ parameter';
is pick([7, 8], 1), 8, 'another array';

sub typed-ret(Box $p, $d --> Int) { $p.plus($d) }
is warm({ typed-ret($box, $_) }), 304, 'a return type';
throws-like { typed-ret($box, 0.5) }, X::TypeCheck::Return, 'the return type still checks';
is typed-ret($box, 1), 6, 'and the routine still works after it';

# --- arguments the body was not compiled for -------------------------------
throws-like { poly($box, 'x') }, Exception, 'an Int parameter still refuses a Str';
throws-like { pick(@l, -1) }, Exception, 'UInt still refuses a negative Int';
is poly(Box.new(x => 1.5), 2), 7, 'another attribute type';
is poly($box, 2 ** 70), (2 ** 70 + 5) * 2, 'a big Int';
is poly($box, any(1, 2)).gist, any(12, 14).gist, 'a junction still autothreads';
is poly($box, |(3,)), 16, 'a slipped argument';

# --- division, div, ** -----------------------------------------------------
sub quot($p, $b) { my $n = $p.x; $n / $b }
is-deeply warm({ quot($box, 2) }), 2.5, 'Int / Int is a Rat';
is-deeply quot($box, 5), 1.0, 'an integral Rat stays a Rat';
is-deeply quot($box, 2e0), 2.5e0, 'Int / Num';
isa-ok quot($box, 0), Rat, 'Int / 0 is a Rat with a zero denominator';

sub idiv($p, $b) { my $n = $p.x; ($n - 12) div $b }
is warm({ idiv($box, 2) }), -4, 'div floors';
is idiv($box, -2), 3, 'div with both signs negative';
throws-like { my $q = idiv($box, 0); $q + 1 }, X::Numeric::DivideByZero, 'div by zero';

sub power($p, $k) { my $n = $p.x; $n ** $k }
is warm({ power($box, 3) }), 125, '**';
is power($box, 40), 5 ** 40, '** past a machine Int';
is-deeply power($box, -1), 0.2, 'a negative exponent';
is-deeply power(Box.new(x => 4e0), 2), 16e0, 'a Num base';

sub rats($p, $r) { my $n = $p.x; ($n + $r) * $r - $r }
is-deeply warm({ rats($box, 0.5) }), 2.25, 'Rat arithmetic';

# --- multi candidates ------------------------------------------------------
multi which(Int $a, $p) { $p.plus($a) }
multi which(Str $a, $p) { $a ~ $p.x }
is warm({ which($_, $box) }), 304, 'the Int candidate';
is warm({ which('s', $box) }), 's5', 'the Str candidate';
multi chain(Int $a, $p) { $p.plus(nextsame) }
multi chain(Any $a, $p) { 10 }
is warm({ chain(1, $box) }), 10, 'nextsame inside a candidate';
multi fact(0, $p) { 1 }
multi fact(Int $n, $p) { $n * fact($n - 1, $p) }
is warm({ fact(5, $box) }), 120, 'recursion through a literal candidate';

# --- a stop part-way through ------------------------------------------------
sub effects($p, $k) {
    my $a = $k + 1;
    $p.note-it;
    my $b = $a * 2;
    my $s = "$b-{$p.x}";
    $a = $a + 1;
    "$s-$a";
}
my $counter = Box.new(x => 1);
is warm({ effects($counter, 3) }), '8-1-5', 'the frame continues with the values so far';
is $counter.seen, 300, 'and no effect runs twice';

sub thrower($p, $k) { my $a = $k; $p.boom if $k == 7; $a }
is warm({ thrower($box, 1) }), 1, 'a body with a call that may die';
throws-like { thrower($box, 7) }, Exception, message => 'boom', 'which dies';
is thrower($box, 2), 2, 'and runs again afterwards';
sub outer-name($p) { $p.who }
class Who { method who() { callframe(1).code.?name // 'none' } }
warm({ outer-name(Who.new) });
ok True, 'a callee may ask for its caller';

# --- what a parameter binds -------------------------------------------------
sub ident($x) { $x }
is warm({ ident($_) }), 299, 'a parameter returned';
is-deeply ident([1, 2]), [1, 2], 'a list comes back as it is';
sub elems-of($x) { my @r = $x, 3; @r.elems }
is warm({ elems-of([1, 2]) }), 2, 'a scalar parameter holds a list as one item';
sub assign-it($p, $k) { $k = $p.x }
throws-like { warm({ assign-it($box, 1) }) }, Exception, 'a parameter is read-only';
sub grow(@a, $p) { @a.push($p.x); @a.elems }
my @g;
is warm({ grow(@g, $box) }), 300, 'an @ parameter is the caller\'s array';

# --- the world changes ------------------------------------------------------
sub wrapped($p) { $p.x + 1 }
is warm({ wrapped($box) }), 6, 'before a wrap';
my $h = &wrapped.wrap(-> $p { 100 + callsame });
is wrapped($box), 106, 'a wrap is seen';
&wrapped.unwrap($h);
is wrapped($box), 6, 'and so is its end';

sub deep($p, $n) { return $p.x if $n == 0; deep($p, $n - 1) }
is warm({ deep($box, 3) }), 5, 'recursion';
is deep($box, 2000), 5, 'deep recursion';

is (await (^4).map({ start { poly($box, 4) } })).join(','), '18,18,18,18', 'from other threads';
