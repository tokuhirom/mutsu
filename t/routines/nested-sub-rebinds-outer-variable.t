use Test;

# A sub declared in a block rebinds the block's own variable with `:=`: the
# block and its other closures read the new binding, whatever the variable's
# type and whoever runs the block (#24390).

plan 65;

sub row($want, &c) {
    my $got = try c().raku;
    is $! ?? $!.^name !! $got, $want, 'row ' ~ ++$;
}

row q‹5›, { my Real $v = 1; my sub b { $v := 5; $v }; my &g = { b() }; my $r = g(); $v };
row q‹5›, { my Real $v = 1; my sub b { $v := 5 }; b(); $v };
row q‹5›, { my Int $v = 1; my sub b { $v := 5 }; b(); $v };
row q‹5›, { my Cool $v = 1; my sub b { $v := 5 }; b(); $v };
row q‹5›, { my Real $v = 1; my &b = { $v := 5 }; b(); $v };
row q‹8›, { my Real $v = 1; my $w = 7; my sub b { $v := $w }; b(); $w = 8; $v };
row q‹"b"›, { my Str $v = "a"; my sub b { $v := "b" }; my &g = { b() }; g(); $v };
row q‹5›, { my Mu $v = 1; my sub b { $v := 5 }; b(); $v };
row q‹5›, { my Numeric $v = 1; my sub b { $v := 5 }; b(); $v };
row q‹5›, { my Real $v; my sub b { $v := 5 }; b(); $v };
row q‹5›, { my Real $v = 1; my sub b { $v = 5 }; b(); $v };
row q‹5›, { my Real $v = 1; my sub b { my sub c { $v := 5 }; c() }; b(); $v };
row q‹5›, { my Real $v = 1; my sub b { $v := 5 }; b(); my sub d { $v }; d() };
row q‹5›, { my Real $v = 1; my sub d { $v }; my sub b { $v := 5 }; b(); d() };
row q‹5›, { my Any $v = 1; my sub b { $v := 5 }; b(); $v };
row q‹5›, { my Int:D $v = 1; my sub b { $v := 5 }; b(); $v };
row q‹5›, { subset P of Int where * > 0; my P $v = 1; my sub b { $v := 5 }; b(); $v };
row q‹Q1›, { class Q1 { }; my Q1 $v = Q1.new; my sub b { $v := Q1 }; b(); $v };
row q‹5›, { my Real $v = 1; for ^2 { my sub b { $v := 5 + $_ }; b() }; $v };
row q‹X::TypeCheck::Binding›, { my Real $v = 1; my sub b { $v := "x" }; b(); $v };
row q‹X::TypeCheck::Binding›, { my Int $v = 1; my sub b { $v := "x" }; b(); $v };
row q‹X::AdHoc›, { my Real $v = 1; my sub b { $v := 5 }; b(); $v = 3; $v };
row q‹5›, { my Int(Str) $v = 1; my sub b { $v := 5 }; b(); $v };
row q‹X::TypeCheck::Assignment›, { my Int $v = 1; my sub b { $v := 5 }; my sub e { $v = "x" }; e(); $v };
row q‹X::TypeCheck::Assignment›, { my Int $v = 1; my sub b { $v := my $z = 5 }; $v = "x"; $v };
row q‹5›, { my Cool $v = 1; my sub b($x) { if $x { $v := 5 } }; b(0); $v = 4; b(0); $v++; $v };
row q‹Cool›, { my Cool $v = 1; my sub b($x) { if $x { $v := 5 } }; b(0); $v = Nil; $v };
row q‹X::TypeCheck::Assignment›, { my Cool $v = 1; my sub b($x) { if $x { $v := 5 } }; b(0); $v = class { }; $v };
row q‹[0, 10, 1, 11, 2, 12]›, { my @r; for ^3 -> $i { my Real $v = $i; my sub b { $v := $i + 10 }; @r.push: $v; b(); @r.push: $v }; @r };
row q‹(4, $(2, $(0, 0)))›, { sub f($n) { my Real $v = $n; my sub b { $v := $n * 2 }; my $x = $n > 0 ?? f($n - 1) !! 0; b(); ($v, $x).flat.List }; f(2) };
row q‹[3, 4]›, { my @a = 1, 2; my sub b { @a := [3, 4] }; b(); @a };
row q‹{:b(2)}›, { my %h = a => 1; my sub b { %h := {b => 2} }; b(); %h };
row q‹Array[Int].new(7)›, { my Int @a = 1, 2; my sub b { @a := Array[Int].new(7) }; b(); @a };
row q‹(1, 5)›, { my $v = 1; my $o := $v; my sub b { $v := 5 }; b(); ($o, $v) };
row q‹(9, 5)›, { my Real $v = 1; my $o := $v; my sub b { $v := 5 }; b(); $o = 9; ($o, $v) };
row q‹(6, 6)›, { my Real $v = 1; my $w = 2; my sub b { $v := $w }; b(); $v = 6; ($v, $w) };
row q‹5›, { my Real $v = 1; my &c = { $v }; my sub b { $v := 5 }; b(); c() };
row q‹2›, { my int $v = 1; my sub b { $v++ }; b(); $v };
row q‹1›, { my Real $v = 1; my sub b { $v := 5 }; $v };
row q‹(1, 5)›, { my Real $v = 1; my sub b { $v := 5 }; my $c = $v; b(); ($c, $v) };
row q‹"Scalar"›, { my Real $v = 1; my sub b { $v := 5 }; $v.VAR.^name };
row q‹"Int"›, { my Real $v = 1; my sub b { $v := 5 }; b(); $v.VAR.^name };
row q‹5›, { my $f = 1; if $f { my Real $v = 1; my sub b { $v := 5 }; b(); $v } };
row q‹1›, { my Real $v = 1; { my Real $v = 2; my sub b { $v := 5 }; b() }; $v };
row q‹5›, { my Real $v = 1; my sub b { $v := 5 }; { my Real $v = 2; b(); }; $v };
row q‹8›, { my Real $v = 1; my sub b(Bool $x) { $v := 5 if $x }; b(False); $v += 2; my sub g($q is rw) { $q = 8 }; g($v); $v };
row q‹3›, { my Real $v is default(3) = 1; my sub b(Bool $x) { $v := 5 if $x }; b(False); $v = Nil; $v };
row q‹Real›, { my Real $v = 1; my sub b(Bool $x) { $v := 5 if $x }; b(False); $v = Nil; $v };
row q‹5›, { my Real $v = 1; my sub b { $v := 5 }; my sub b2 { b(); $v }; b2() };
row q‹4›, { my Real ($v, $w) = 1, 2; my sub b { $v := $w }; b(); $w = 4; $v };
row q‹X::TypeCheck::Assignment›, { subset P2 of Int where * > 0; my P2 $v = 1; my sub b(Bool $x) { $v := 5 if $x }; b(False); $v = -1; $v };
row q‹-1›, { my Real $v = 1; my sub b(Bool $x) { $v := 5 if $x }; b(False); $v = -1; $v };
row q‹5›, { my $v = 1; my sub b { $v := 5 }; b(); my $w := $v; $w };
row q‹5›, { my $v = 1; my &c = { $v }; my sub b { $v := 5 }; b(); c() };
row q‹7›, { my $v = 1; my &c = { $v = 7 }; my sub b(\x) { $v := x }; my $z = 3; b($z); c(); $z };
row q‹10›, { my Int $v = 1; my &c = { $v }; my sub b { $v := 5 }; b(); c() + $v };
row q‹[3]›, { my @a = 1, 2; my &c = { @a }; my sub b { @a := [3] }; b(); c() };
row q‹X::TypeCheck::Assignment›, { my %h = a => 1; my &c = { %h }; my sub b { %h := {b => 2} }; b(); c() };
row q‹X::Method::NotFound›, { my $v = 1; my @c; for ^2 { my $w = $_; my &c = { $w }; my sub b { $w := $w + 10 }; b(); @c.push: &c }; @c.map(*.()).list };
row q‹5›, { my $v = 1; my $n = 2; if $n { my &c = { $v }; my sub b { $v := 5 }; b(); c() } };
row q‹5›, { my $v = 1; my &c = { $v }; if 1 { my sub b { $v := 5 }; b() }; c() };
row q‹5›, { my $v = 1; my &c = { $v }; while $v == 1 { my sub b { $v := 5 }; b() }; c() };
row q‹[0, 9, 2]›, { my @l = (^3).map: { my $q = $_; my &c = { $q }; my sub b { $q := 9 }; b() if $q == 1; c() }; @l };
row q‹5›, { my $v = 1; my sub b { $v := 5; my $v2 = 3 }; my &d = &b; d(); $v };
row q‹(4, 1)›, { sub mk { my $v = 1; my &g = { $v }; my sub s($x) { $v := $x }; &g, &s }; my ($g, $s) = mk(); $s(4); my ($g2, $) = mk(); $g(), $g2() };
