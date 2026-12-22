use Test;

# Hot methods whose operands the machine code of a compiled body holds in
# registers (ADR-22989 N3): arithmetic and compares over mixed kinds, type
# tests, and operands kept across an op the machine code does not run itself.

plan 24;

class Obj { has $.n; method val { $!n } }

class C {
    has $.i = 3;
    has $.f = 1.5e0;
    has $.o = Obj.new(n => 4);
    has $.r = 1/3;
    method one { 1 }
    method mixed($a, $b) { self.one; ($a + $b) * ($a - $b) + $!i * $!f }
    method cmp($a, $b) { self.one; ($a < $b) ~ ($a <= $b) ~ ($a == $b) ~ ($a != $b) ~ ($a >= $b) ~ ($a > $b) }
    method held($a) { $a * 2 + self.one }
    method held2($a) { ($a + 1) * (self.one + $a) - ($!i + self.one) }
    method branch($a) { self.one; my $t = 0; if $a > 2 { $t = $a * 2 } else { $t = $a - 1 }; $t + $a }
    method logic($a, $b) { self.one; $a > 1 && $b > 1 }
    method logic2($a, $b) { self.one; $a > 1 || $b > 1 }
    method neg($a) { self.one; !($a == 1) }
    method numeric($v) { self.one; my $x = $v; $x ~~ Numeric:D && !($x.isNaN || $x ~~ Inf | -Inf) }
    method typed(Num:D $v) { self.one; my Num:D $x = $v * 2e0; $x }
    method obj { self.one; my $l = $!o; my $m = $l; $m.val + $l.val }
    method rat { self.one; $!r + $!r }
    method acc($n) { my $s = 0; my $p = 1; for ^$n -> $k { $s += $k * $!f; $p *= 2; self.one }; $s + $p }
    method grow($n) { self.one; $n * $n }
}

my $c = C.new;
sub hot(&f, $n = 300) { my $r; $r = f() for ^$n; $r }

is hot({ $c.mixed(5, 3) }), 20.5, 'Int with Int, then with a Num';
is hot({ $c.mixed(5e0, 3) }), 20.5, 'Num with Int';
is hot({ $c.mixed(5, 3e0) }), 20.5, 'Int with Num';
is hot({ $c.cmp(1, 2) }), 'TrueTrueFalseTrueFalseFalse', 'Int compares';
is hot({ $c.cmp(2e0, 2) }), 'FalseTrueTrueFalseTrueFalse', 'mixed compares';
is hot({ $c.cmp(NaN, 1e0) }), 'FalseFalseFalseTrueFalseFalse', 'NaN compares';
is hot({ $c.held(21) }), 43, 'an operand held across a call';
is hot({ $c.held2(4) }), 21, 'two of them';
is hot({ $c.branch(5) }), 15, 'one way of a branch';
is hot({ $c.branch(1) }), 1, 'the other';
is-deeply hot({ $c.logic(2, 2) }), True, '&& of two compares';
is-deeply hot({ $c.logic(1, 2) }), False, '&& short-circuits';
is-deeply hot({ $c.logic2(1, 1) }), False, '|| of two compares';
is-deeply hot({ $c.neg(1) }), False, 'a negated compare';
is-deeply hot({ $c.numeric(2.5e0) }), True, 'a Num is Numeric and finite';
is-deeply [$c.numeric(NaN), $c.numeric(Inf), $c.numeric(-Inf), $c.numeric(7), $c.numeric('x')],
    [False, False, False, True, False], 'NaN, the infinities, an Int and a Str after it';
is hot({ $c.typed(1.25e0) }), 2.5e0, 'a typed variable';
dies-ok { $c.typed('x') }, 'a value of another type is still refused';
is hot({ $c.obj }, 600), 8, 'an object copied between variables';
is-deeply hot({ $c.rat }), 2/3, 'Rats are left to the operators';
is $c.acc(10), 67.5 + 1024, 'a loop accumulates';
is hot({ $c.acc(40) }, 50), 780 * 1.5 + 2 ** 40, 'and again once hot';
is $c.acc(70), 2415 * 1.5e0 + 2 ** 70, 'an Int that outgrows the machine word';
is-deeply hot({ $c.grow(5) }) + $c.grow(10 ** 12), 25 + 10 ** 24, 'a product that does';
