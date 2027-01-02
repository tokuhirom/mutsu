use MONKEY;
use Test;
# `=:=` of two captured names bound to one object (#26116).

# What the program prints.
sub output(Str $program) {
    my $printed = '';
    my $out = class { method print(*@parts) { $printed ~= @parts.join; True }; method flush { }; method nl-out { "\n" } }.new;
    { my $*OUT = $out; EVAL $program }
    $printed
}

my @cases = (
    Q｢my class K { }; my $A := K.new; my $B := $A; say $B =:= $A; sub t { $B =:= $A }; say t(); sub u { my $c := $A; $c =:= $A }; say u(); my &v = { $B =:= $A }; say v()｣,
    Q｢use nqp; my class K { }; my $A := K.new; my $B := $A; say nqp::eqaddr($B, $A); sub t { nqp::eqaddr($B, $A) }; say t()｣,
    Q｢use nqp; my class K { }; my $A = K.new; my $B := $A; say nqp::eqaddr($B, $A); sub t { nqp::eqaddr($B, $A) }; say t()｣,
    Q｢use nqp; my class K { }; my $A = K.new; my $B = $A; say nqp::eqaddr($B, $A); sub t { nqp::eqaddr($B, $A) }; say t()｣,
    Q｢use nqp; my class K { }; my $A = K.new; my $B := K.new; say nqp::eqaddr($B, $A); sub t { nqp::eqaddr($A, $A) }; say t(); sub u { nqp::eqaddr($B, $B) }; say u()｣,
    Q｢use nqp; my class K { }; my $A = K.new; my \c = $A; my $B := $A<>; say nqp::eqaddr($B, $A); sub t { nqp::eqaddr(c, $A) }; say t(); sub u { nqp::eqaddr($B, $A) }; say u(); say nqp::eqaddr(nqp::decont($A), $B)｣,
    Q｢use nqp; my $A := Any.^find_method('values'); sub t($v) { my $w := $v.^find_method('values'); nqp::eqaddr($w, $A) }; my class K { }; say t(K.new)｣,
    Q｢use nqp; my $A := Any.^find_method('values'); sub t($v) { nqp::eqaddr($v.^find_method('values'), $A) }; my class K { }; say t(K.new)｣,
    Q｢use nqp; my $A := Any.^find_method('values'); my class K { }; my $w := K.new.^find_method('values'); say nqp::eqaddr($w, $A)｣,
    Q｢use nqp; my $A := Any.^find_method('values'); my class K { }; my $v = K.new;  my $w := $v.^find_method('values'); say nqp::eqaddr($w, $A)｣,
    Q｢use nqp; my $A := Any.^find_method('values'); say nqp::eqaddr(Any.^find_method('values'), $A); { say nqp::eqaddr(Any.^find_method('values'), $A) }; sub t { nqp::eqaddr(Any.^find_method('values'), $A) }; say t()｣,
    Q｢use nqp; my class K { }; my $A := K.new; my $B := $A; sub t { nqp::eqaddr($B, $A) }; say t()｣,
    Q｢use nqp; my class K { }; my $A := K.new; my $B := $A; sub t($v) { my $w := $v; nqp::eqaddr($w, $A) }; say t($B)｣,
    Q｢use nqp; my $A := Any.^find_method('values'); sub t($v) { my $w := $v.^find_method('values'); $w === $A }; my class K { }; say t(K.new)｣,
    Q｢use nqp; my $ANY := Any.^find_method('values'); my $MAP := Map.^find_method('values'); my class K is Hash { method AT-KEY($k) { 5 } }; my sub t($v) { my $values := $v.^find_method('values'); nqp::eqaddr($values, $ANY) || nqp::eqaddr($values, $MAP) }; say t(K.new); say t({a => 1}); say t(Map.new)｣,
);
my @expected = (
    "True\nTrue\nTrue\nTrue\n",
    "1\n1\n",
    "1\n1\n",
    "0\n0\n",
    "0\n1\n1\n",
    "0\n1\n0\n1\n",
    "1\n",
    "1\n",
    "1\n",
    "1\n",
    "1\n1\n1\n",
    "1\n",
    "0\n",
    "True\n",
    "1\n1\n1\n",
);

plan +@cases;
for @cases Z @expected -> ($program, $expected) {
    is output($program), $expected, $program.substr(0, 90);
}
