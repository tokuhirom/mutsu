use Test;
plan 6;

# A `return` inside a block of a routine called by its qualified name
# (`R::a(...)`) returns from that routine (#22874, Arrow::IPC's parse-format).
package R {
    our sub a($v) { -> $x { return $x }($v); 'none' }
    our sub b($v) { if $v -> ($bw, $sgn) { return $bw }; 'none' }
    our sub c($v, :$n) { -> $x { return $x * 2 }($v); 'none' }
}
package A::B { our sub f($v) { -> $x { return "f $x" }($v); 'none' } }

is R::a(8), 8, 'a pointy block returns from a qualified call';
is R::b((64, True)), 64, 'an if block with an unpacking signature';
is R::b((8, True)), 8, 'and again on the next call';
is R::c(4, :n), 8, 'with a named argument';
is A::B::f(1), 'f 1', 'a nested package';
sub w { my $r = R::a(3); "after $r" }
is w(), 'after 3', 'the caller keeps running after the qualified call returns';
