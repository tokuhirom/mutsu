use Test;

# ADR-20111 Option S: a call whose result is directly an argument of the
# enclosing call may return a plain parameter bare, owing its read-only
# Scalar; the enclosing call pays the Scalar unless its parameter binds the
# value (#20099). Every observable answer is rakudo's; checked against it.

plan 24;

sub tak($x, $y, $z) {
    if $y < $x { return tak(tak($x - 1, $y, $z), tak($y - 1, $z, $x), tak($z - 1, $x, $y)) }
    return $z;
}
is tak(12, 8, 4), 5, 'a recursive call over owed arguments';
is tak(1, 2, 3).VAR.^name, 'Scalar', 'a call outside an argument keeps its Scalar';

sub s($k) { $k }
sub r(\x) { x.VAR.^name }
is r(s(1)), 'Scalar', 'a sigilless parameter sees the Scalar';
sub rr($a is raw) { $a.VAR.^name }
is rr(s(2)), 'Scalar', 'an `is raw` parameter sees the Scalar';
sub t2(\a, $b) { a.VAR.^name ~ '/' ~ $b }
is t2(s(5), s(6)), 'Scalar/6', 'a raw position next to a value position';
sub p($a) { $a.VAR.^name }
is p(s(3)), 'Scalar', 'a plain parameter is still a read-only Scalar';
sub q($a, $b) { $a + $b }
is q(s(1), s(2)), 3, 'a plain parameter binds the value';

sub w($a) { $a.VAR.^name }
&w.wrap(-> \x { callsame() ~ '+' ~ x.VAR.^name });
is w(s(8)), 'Scalar+Scalar', 'a wrapper with a raw parameter sees the Scalar';

my @g = gather { take s(9); take r(s(10)) };
is-deeply @g, [9, 'Scalar'], 'inside a gather';

sub ro($a) { $a = 5 }
throws-like { ro(s(1)) }, X::AdHoc, 'the parameter is read-only';

multi mm(\x) { x.VAR.^name }
is mm(s(4)), 'Scalar', 'a multi candidate with a raw parameter sees the Scalar';
is say(s(11)).WHAT.^name, 'Bool', 'a builtin takes the argument';
is (s(3), s(4)).map({ .VAR.^name }).join(','), 'Scalar,Scalar', 'list elements keep their Scalars';

sub deep($n) { $n < 1 ?? 0 !! deep(s($n) - 1) }
is deep(50), 0, 'an owed argument inside an operator operand';

# A Pair result: the argument stays a positional Pair in its Scalar.
sub pp($p) { $p }
sub pk($a) { $a.^name ~ '/' ~ $a.VAR.^name ~ '/' ~ $a.key }
is pk(pp((a => 1))), 'Pair/Scalar/a', 'a Pair passed through binds a plain parameter';
is r(pp((b => 2))), 'Scalar', 'a Pair passed through keeps its Scalar';
sub pn(*%h) { %h.keys.sort.join(',') ~ '|' }
is pn(|pp((c => 3))), 'c|', 'a slipped Pair result is a named argument';
sub pos(*@a) { @a.map(*.^name).join(',') }
is pos(pp((d => 4)), pp(5)), 'Pair,Int', 'a Pair result stays positional';

# `return f(...)` hands on what `f` returned, the parameter's Scalar included.
sub fw($a) { return s($a) }
is r(fw(1)), 'Scalar', 'a forwarded result keeps the Scalar for a raw parameter';
is fw(3).VAR.^name, 'Scalar', 'a forwarded result is the Scalar at a plain call';
is fw(4) + 1, 5, 'a forwarded result read as a value';
sub fw2($a) { return fw($a) }
is r(fw2(5)), 'Scalar', 'forwarded through two returns';
throws-like { ro(fw2(7)) }, X::AdHoc, 'a forwarded argument stays read-only';
sub fw3($a) { if $a { return s($a) }; 0 }
is r(fw3(8)), 'Scalar', 'a forwarded result from a nested block';
