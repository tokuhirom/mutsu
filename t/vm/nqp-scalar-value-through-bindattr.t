use MONKEY;
use Test;
# `nqp::getattr`/`nqp::bindattr` of a Scalar's own `$!value` (#26116).

# What the program prints.
sub output(Str $program) {
    my $printed = '';
    my $out = class { method print(*@parts) { $printed ~= @parts.join; True }; method flush { }; method nl-out { "\n" } }.new;
    { my $*OUT = $out; EVAL $program }
    $printed
}

my @cases = (
    Q｢use nqp; my class B { method FALLBACK($n, |c) { "fb $n" } }; my class U is B { has Str $.a; has $.b; }; my \c = nqp::create(U); say c.a.raku; say c.b.raku; for U.^attributes -> $x { my \t = $x.get_value(c); nqp::bindattr(t, Scalar, '$!value', Str) }; say c.a.raku｣,
    Q｢use nqp; my class B { method FALLBACK($n, |c) { "fb $n" } }; my class U is B { has Str $.a; has $.b; }; my class W { has U $.u .= new; }; my \c = nqp::create(U); my \w = nqp::create(W); for W.^attributes -> $x { my \t = $x.get_value(w); nqp::bindattr(t, Scalar, '$!value', c) }; my $s = w; say $s.u.a.raku; say $s.u.b.raku｣,
    Q｢use nqp; my class W { has $.u; }; my \w = nqp::create(W); my $x = W.^attributes[0]; my \t = $x.get_value(w); say nqp::iscont(t); nqp::bindattr(t, Scalar, '$!value', 5); say w.u｣,
    Q｢use nqp; my class W { has $.u; }; my \w = nqp::create(W); my $x = W.^attributes[0]; my \t = $x.get_value(w); t = 5; say w.u｣,
    Q｢use nqp; my class W { has $.u = 3; }; my \w = W.new; my $x = W.^attributes[0]; my \t = $x.get_value(w); nqp::bindattr(t, Scalar, '$!value', 5); say w.u｣,
    Q｢use nqp; my class W { has Int $.u; }; my \w = nqp::create(W); my $x = W.^attributes[0]; my \t = $x.get_value(w); say t.VAR.default.raku; say t.VAR.^name; nqp::bindattr(t, Scalar, '$!value', 5); say w.u｣,
    Q｢use nqp; my class W { has $.u; }; my class C { has $.z = 8 }; my \w = nqp::create(W); for W.^attributes -> $x { my \t = $x.get_value(w); nqp::bindattr(t, Scalar, '$!value', C.new); }; say w.u.z｣,
    Q｢use nqp; my class W { has $.u; }; my \w = nqp::create(W); for W.^attributes -> $x { my \t = $x.get_value(w); if nqp::iscont(t) { say nqp::eqaddr(t.VAR.WHAT, Scalar); nqp::bindattr(t, Scalar, '$!value', 7) } }; say w.u｣,
    Q｢use nqp; my class W { has $.u; }; sub cp(Mu \ty, Mu \v) { my \w = nqp::create(ty); for ty.^attributes -> $x { my \t = $x.get_value(w); my \d = t.VAR.default; nqp::bindattr(t, Scalar, '$!value', v) }; w }; say cp(W, 6).u; my $q = cp(W, cp(W, 6)); say $q.u.u｣,
    Q｢use nqp; my $x = 3; nqp::bindattr($x, Scalar, '$!value', 5); say $x｣,
    Q｢use nqp; my $x = 3; my \t = $x; nqp::bindattr(t, Scalar, '$!value', 5); say $x｣,
    Q｢use nqp; my @x = 3; my \t = @x[0]; nqp::bindattr(t, Scalar, '$!value', 5); say @x｣,
    Q｢use nqp; sub f(Mu \t, $v) { nqp::bindattr(t, Scalar, '$!value', $v); nqp::getattr(t, Scalar, '$!value') }; my $x = 3; my $s = 0; for ^500 { $s += f($x, $_) }; say $s; say $x｣,
    Q｢use nqp; my Int $x = 3; nqp::bindattr($x, Scalar, '$!value', "s"); say $x; $x = 4; say $x; try $x = "q"; say $x｣,
);
my @expected = (
    "Str\nAny\nStr\n",
    "Str\nAny\n",
    "1\n5\n",
    "5\n",
    "5\n",
    "Int\nScalar\n5\n",
    "8\n",
    "1\n7\n",
    "6\n6\n",
    "5\n",
    "5\n",
    "[5]\n",
    "124750\n499\n",
    "s\n4\n4\n",
);

plan +@cases;
for @cases Z @expected -> ($program, $expected) {
    is output($program), $expected, $program.substr(0, 90);
}
