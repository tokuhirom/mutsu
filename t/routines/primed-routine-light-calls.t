# Calls of a routine primed with `.assuming`, each made several times so that
# the fast call path answers them. The expected rows are rakudo's.
my @got;
sub show(&c) { my @r; for ^3 { @r.push: (try c()) // ('DIED ' ~ $!.^name) }; @got.push: @r.map(*.raku).join(' | ') }
sub f($x, $y) { $x ~ '-' ~ $y }
sub i(Int $x, Int $y) { $x + $y }
sub o($x, $y = 7, $z?) { "$x $y {$z // 'none'}" }
sub a(@a, @b) { @a.push(1) if @a.elems < 3; @a.elems * 10 + @b.elems }
sub s($x, *@r) { $x ~ @r.raku }
sub sn($x, *%h) { $x ~ %h.sort.raku }
sub rt(Int $x, Int $y --> Str) { $x + $y }
sub rw($x, $y is rw) { $y = $x; $y }
sub cp($x is copy, $y) { $x++; $x + $y }
sub nm($x, :$n = 5) { $x + $n }
sub st($x, $y) { state $c = 0; $c += $x; $c + $y }
sub rr($x, $y) { return $x * 2 if $y > 1; $x }
sub ro($x, $y) { $x = 5 }
sub wh($x where * > 1, $y) { $x + $y }
sub dl($x, $y) { $_ = $y; $_ + $x }
sub slf($x, $y) { $y <= 0 ?? $x !! samewith($x, $y - 1) }
sub cl($x, $y) { -> $z { $x + $y + $z } }
multi mu(Int $x, $y) { "int$x$y" }; multi mu(Str $x, $y) { "str$x$y" }
sub tp($x, $y) { my @l = $x, $y; @l.map({ $_ * 2 }).sum }
sub fl($x, $y) { fail "no" if $y > 1; $x }
my $g = 10; sub gl($x, $y) { $g++; $x + $y + $g }
my &f1 = &f.assuming(1); my &f2 = &f.assuming(*, 2); my &f3 = &f.assuming(1, 2); my &f12 = &f.assuming(1).assuming(2);
show { f1(5) }; show { f2(5) }; show { f3() }; show { f12() }; show { f1() }; show { f1(1, 2) }; show { f2() };
my &i1 = &i.assuming(1); show { i1(5) }; show { i1("x") }; my &i2 = &i.assuming(*, 3); show { i2(4) }; show { i2(4.5) };
my &o1 = &o.assuming(1); show { o1() }; show { o1(2) }; show { o1(2, 3) }; my &o2 = &o.assuming(*, *, 3); show { o2(1, 2) };
my @x = 0; my &a1 = &a.assuming(@x); show { a1([1,2]) }; @got.push: ~@x.elems; show { a1((1,2,3)) }; show { a1(5) };
my &s1 = &s.assuming(1); show { s1(2, 3) }; show { s1() }; show { s1((1,2), 3) };
my &sn1 = &sn.assuming(1); show { sn1(:b(2)) }; show { sn1() };
my &rt1 = &rt.assuming(1); show { rt1(2) };
my &rw1 = &rw.assuming(9); show { my $q = 1; rw1($q); $q }; show { rw1(1) };
my $cpv = 1; my &cp1 = &cp.assuming($cpv); show { cp1(2) }; @got.push: ~$cpv; $cpv = 100; show { cp1(2) };
my &nm1 = &nm.assuming(1); show { nm1() }; show { nm1(:n(3)) }; my &nm2 = &nm.assuming(:n(4)); show { nm2(1) };
my &st1 = &st.assuming(1); my &st2 = &st.assuming(10); show { st1(0) }; show { st2(0) }; show { st(0, 0) };
my &rr1 = &rr.assuming(3); show { rr1(1) }; show { rr1(2) };
my &ro1 = &ro.assuming(1); show { ro1(1) };
my &wh1 = &wh.assuming(1); show { wh1(1) }; my &wh2 = &wh.assuming(3); show { wh2(1) };
my &dl1 = &dl.assuming(3); show { $_ = 42; dl1(1) + $_ };
my &cl1 = &cl.assuming(1); show { cl1(2)(3) };
my &mu1 = &mu.assuming(1); show { mu1(2) }; my &mu2 = &mu.assuming("a"); show { mu2(2) };
my &tp1 = &tp.assuming(1); show { tp1(2) };
my &fl1 = &fl.assuming(1); show { fl1(1) }; show { my $r = fl1(2); $r.defined };
my &gl1 = &gl.assuming(1); show { gl1(2) };
sub outer($k) { sub inner($x, $y) { $x + $y + $k }; my &in = &inner.assuming(1); (^3).map({ in($_) }).list }
show { outer(10) }; show { outer(20) };
show { f1(any(1,2)).raku }; show { f1(|(1,)) }; show { f1(a => 1) }; show { f1((a => 1)) };
show { (1,2,3).map(&f1).list }; show { (1,2,3).map({ f1($_) }).list };
show { my $h = 1; $h = f1($h) for ^3; $h };
sub jt(Int $a, Int $b) { $b.raku }
sub jr($a, $b --> Str) { $b.raku }
sub jm(Mu $a, $b) { $a.raku }
my &jt1 = &jt.assuming(1); show { jt1(1|2) };
my &jr1 = &jr.assuming(*, 1); show { jr1(1|2) };
my &jm1 = &jm.assuming(*, 1); show { jm1(1|2) };
&f.wrap(-> $x, $y { 'W' ~ callsame }); show { f1(5) };

my @expected = q:to/END/.lines;
    "1-5" | "1-5" | "1-5"
    "5-2" | "5-2" | "5-2"
    "1-2" | "1-2" | "1-2"
    "1-2" | "1-2" | "1-2"
    "DIED X::AdHoc" | "DIED X::AdHoc" | "DIED X::AdHoc"
    "DIED X::AdHoc" | "DIED X::AdHoc" | "DIED X::AdHoc"
    "DIED X::AdHoc" | "DIED X::AdHoc" | "DIED X::AdHoc"
    6 | 6 | 6
    "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter"
    7 | 7 | 7
    "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter"
    "1 7 none" | "1 7 none" | "1 7 none"
    "1 2 none" | "1 2 none" | "1 2 none"
    "1 2 3" | "1 2 3" | "1 2 3"
    "1 2 3" | "1 2 3" | "1 2 3"
    22 | 32 | 32
    3
    33 | 33 | 33
    "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter"
    "1[2, 3]" | "1[2, 3]" | "1[2, 3]"
    "1[]" | "1[]" | "1[]"
    "1[1, 2, 3]" | "1[1, 2, 3]" | "1[1, 2, 3]"
    "1(:b(2),).Seq" | "1(:b(2),).Seq" | "1(:b(2),).Seq"
    "1().Seq" | "1().Seq" | "1().Seq"
    "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return"
    9 | 9 | 9
    "DIED X::Parameter::RW" | "DIED X::Parameter::RW" | "DIED X::Parameter::RW"
    4 | 4 | 4
    1
    103 | 103 | 103
    6 | 6 | 6
    4 | 4 | 4
    5 | 5 | 5
    1 | 2 | 3
    13 | 23 | 33
    33 | 33 | 33
    3 | 3 | 3
    6 | 6 | 6
    "DIED X::AdHoc" | "DIED X::AdHoc" | "DIED X::AdHoc"
    "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter"
    4 | 4 | 4
    46 | 46 | 46
    6 | 6 | 6
    "int12" | "int12" | "int12"
    "stra2" | "stra2" | "stra2"
    6 | 6 | 6
    1 | 1 | 1
    Bool::False | Bool::False | Bool::False
    14 | 15 | 16
    $(11, 12, 13) | $(11, 12, 13) | $(11, 12, 13)
    $(21, 22, 23) | $(21, 22, 23) | $(21, 22, 23)
    "any(\"1-1\", \"1-2\")" | "any(\"1-1\", \"1-2\")" | "any(\"1-1\", \"1-2\")"
    "1-1" | "1-1" | "1-1"
    "DIED X::AdHoc" | "DIED X::AdHoc" | "DIED X::AdHoc"
    "1-a\t1" | "1-a\t1" | "1-a\t1"
    $("1-1", "1-2", "1-3") | $("1-1", "1-2", "1-3") | $("1-1", "1-2", "1-3")
    $("1-1", "1-2", "1-3") | $("1-1", "1-2", "1-3") | $("1-1", "1-2", "1-3")
    "1-1-1-1" | "1-1-1-1" | "1-1-1-1"
    any("1", "2") | any("1", "2") | any("1", "2")
    any("1", "1") | any("1", "1") | any("1", "1")
    "any(1, 2)" | "any(1, 2)" | "any(1, 2)"
    "W1-5" | "W1-5" | "W1-5"
    END

say '1..' ~ @expected.elems;
for @expected.kv -> $i, $want {
    my $same = (@got[$i] // '') eq $want;
    say ($same ?? 'ok ' !! 'not ok '), $i + 1, ' - primed call ', $i + 1;
    note "# got  @got[$i]\n# want $want" unless $same;
}
