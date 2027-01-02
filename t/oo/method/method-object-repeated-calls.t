# Calls through Method objects (`.^lookup`) and ones primed with `.assuming`, each
# made several times so that the remembered object answers them. The expected
# rows are rakudo's; a call that finds no candidate only has to die.
my @got;
sub show(&c) { my @r; for ^5 { @r.push: (try c()) // ('DIED ' ~ ($!.^name eq any(<X::Method::NotFound X::AdHoc X::Multi::NoMatch>) ?? 'dispatch' !! $!.^name)) }; @got.push: @r.map(*.raku).join(' | ') }
role Ro { method rm($x) { "rm$x" ~ self.^name }; method both { 'role' } }
class B { has $.v = 1; has @.l; method m($x, $y = 5) { "B$!v-$x-$y" }; method over($x) { "Bo$x" }; method nx($x) { "Bn$x" };
  multi method mu(Int $x) { "int$x" }; multi method mu(Str $x) { "str$x" }; multi method mu(@a) { "arr{@a.elems}" };
  method nm($x, :$n = 3) { "$x/$n" }; method rw($x is rw) { $x++; $x }; method raw(\x) { x = 9; x }; method sl(*@a) { @a.elems ~ @a.raku };
  method !priv($x) { "p$x" }; method pr { self.^private_method_table<priv> // self.^find_private_method('priv') }; method typed(Int $x --> Str) { $x }; method ty2(Int $x --> Int) { $x + 1 };
  method set($x) { $!v = $x; self }; method inc { $!v++ }; method push-l($x) { @!l.push: $x; @!l.elems }; method sw($x) { $x <= 0 ?? "end" !! samewith($x - 1) };
  submethod sub1($x) { "s$x" }; method cls { self.defined ?? 'inst' !! 'type' }; method ret($x) { return $x * 2 if $x > 1; 'small' }; method rwret is rw { $!v };
  method topic($x) { $_ = $x; $_ + 1 }; method st($x) { state $c = 0; $c += $x }; method f($x) { fail 'no' }; method w($x where * > 2) { "w$x" }; method cp($x is copy) { $x ~= 'c'; $x } }
class D is B does Ro { method over($x) { "Do$x" }; method nx($x) { "Dn$x" ~ callsame }; multi method mu(Num $x) { "num$x" } }
my $b = B.new; my $d = D.new(:v(2)); my $q = 5; my @arr = 1, 2;
for <m over nx mu typed ty2 cp ret topic> -> $n {
  my &bm = B.^lookup($n); my &dm = D.^lookup($n); my &fm = $d.^find_method($n); my $sm = B.^lookup($n);
  my $arg = 4;
  show { bm($b, 4) }; show { bm($d, 4) }; show { dm($d, 4) } ; show { dm($b, 4) }; show { fm($d, 4) }; show { $sm($b, 4) }; show { $b.$sm(4) }; show { $d.$sm(4) }; show { bm($b, $arg) };
  my &pb = &bm.assuming($b); my &pd = &bm.assuming($d); show { pb(4) }; show { pd(4) }; show { pb($arg) };
  show { bm($b) }; show { bm() }; show { bm($b, 'x') }; show { bm($b, 4, 5, 6) }; show { bm(3, 4) }; show { pb() };
}
my &mu = B.^lookup('mu'); show { mu($b, $_ %% 2 ?? 1 !! 'a') for ^2; mu($b, 'z') ~ mu($b, 3) ~ mu($b, [1,2]) ~ mu($d, 1) }; my &mud = D.^lookup('mu'); show { mud($d, 1e0) }; show { mud($d, 1) }; show { mu($d, 1e0) };
my &nm = B.^lookup('nm'); show { nm($b, 1) }; show { nm($b, 1, :n(7)) }; show { nm($b, 1, |{n => 8}) }; show { nm($b, |(2,)) }; my &pnm = &nm.assuming($b, :n(9)); show { pnm(1) };
my &rw = B.^lookup('rw'); show { my $z = 1; rw($b, $z); $z }; show { rw($b, 1) }; my &prw = &rw.assuming($b); show { my $z = 1; prw($z); $z };
my &raw = B.^lookup('raw'); show { my $z = 1; raw($b, $z); $z };
my &sl = B.^lookup('sl'); show { sl($b, 1, 2) }; show { sl($b, @arr) }; show { sl($b) };
my &set = B.^lookup('set'); show { set($b, ++$q).v }; show { $b.v }; my &inc = B.^lookup('inc'); show { inc($b) }; my &pi = &inc.assuming($b); show { pi() }; show { $b.v };
my &pl = B.^lookup('push-l'); show { pl($b, 1) }; my &sw = B.^lookup('sw'); show { sw($b, 3) };
my &s1 = B.^lookup('sub1'); show { s1($b, 1) }; show { s1($d, 1) }; my &cls = B.^lookup('cls'); show { cls(B) }; show { cls($b) }; show { cls(D) }; my &pc = &cls.assuming(B); show { pc() };
my &rr = B.^lookup('rwret'); show { rr($b) }; show { rr($b) = 3; $b.v };
my &st = B.^lookup('st'); show { st($b, 1) }; show { st($d, 1) }; show { $b.st(1) }; my &f = B.^lookup('f'); show { f($b, 1).defined }; my &w = B.^lookup('w'); show { w($b, 3) }; show { w($b, 1) };
my &rm = D.^lookup('rm'); show { rm($d, 1) }; my &rm2 = Ro.^lookup('rm'); show { rm2($d, 1) }; show { $d.&rm(1) }; my &bo = D.^lookup('both'); show { bo($d) };
my &v = B.^lookup('v'); show { v($b) }; my &ba = B.^lookup('m').assuming($b, 1); show { ba() }; show { ba(2) }; my &bs = B.^lookup('m').assuming(*, 7); show { bs($b) }; show { bs($d, 8) };
show { B.^lookup('m')($b, 1) }; show { (1..3).map(&ba).list }; show { my $x = 1; my &h = &ba; h($x) };
my class E { method CALL-ME($x) { "cm$x" } }; my $e = E.new; show { $e(1) };
# declarations added while the objects live
my &mm = B.^lookup('m'); show { mm($b, 1) }; B.^add_method('m2', method { 'm2' }); B.^compose; show { mm($b, 1) }; my &m2 = B.^lookup('m2'); show { m2($b) };
sub each($o, &c) { (^3).map({ c($o, $_) }).List }; show { each($b, &mm) }; show { each($d, D.^lookup('over')) }; show { each($d, B.^lookup('over')) };
my &io = B.^lookup('over'); &io.wrap(method ($x) { 'W' ~ callsame }); show { io($b, 1) }; show { $b.over(1) }; show { mm($b, 1) };

my @expected = q:to/END/.lines;
    "B1-4-5" | "B1-4-5" | "B1-4-5" | "B1-4-5" | "B1-4-5"
    "B2-4-5" | "B2-4-5" | "B2-4-5" | "B2-4-5" | "B2-4-5"
    "B2-4-5" | "B2-4-5" | "B2-4-5" | "B2-4-5" | "B2-4-5"
    "B1-4-5" | "B1-4-5" | "B1-4-5" | "B1-4-5" | "B1-4-5"
    "B2-4-5" | "B2-4-5" | "B2-4-5" | "B2-4-5" | "B2-4-5"
    "B1-4-5" | "B1-4-5" | "B1-4-5" | "B1-4-5" | "B1-4-5"
    "B1-4-5" | "B1-4-5" | "B1-4-5" | "B1-4-5" | "B1-4-5"
    "B2-4-5" | "B2-4-5" | "B2-4-5" | "B2-4-5" | "B2-4-5"
    "B1-4-5" | "B1-4-5" | "B1-4-5" | "B1-4-5" | "B1-4-5"
    "B1-4-5" | "B1-4-5" | "B1-4-5" | "B1-4-5" | "B1-4-5"
    "B2-4-5" | "B2-4-5" | "B2-4-5" | "B2-4-5" | "B2-4-5"
    "B1-4-5" | "B1-4-5" | "B1-4-5" | "B1-4-5" | "B1-4-5"
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "B1-x-5" | "B1-x-5" | "B1-x-5" | "B1-x-5" | "B1-x-5"
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter"
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "Bo4" | "Bo4" | "Bo4" | "Bo4" | "Bo4"
    "Bo4" | "Bo4" | "Bo4" | "Bo4" | "Bo4"
    "Do4" | "Do4" | "Do4" | "Do4" | "Do4"
    "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter"
    "Do4" | "Do4" | "Do4" | "Do4" | "Do4"
    "Bo4" | "Bo4" | "Bo4" | "Bo4" | "Bo4"
    "Bo4" | "Bo4" | "Bo4" | "Bo4" | "Bo4"
    "Bo4" | "Bo4" | "Bo4" | "Bo4" | "Bo4"
    "Bo4" | "Bo4" | "Bo4" | "Bo4" | "Bo4"
    "Bo4" | "Bo4" | "Bo4" | "Bo4" | "Bo4"
    "Bo4" | "Bo4" | "Bo4" | "Bo4" | "Bo4"
    "Bo4" | "Bo4" | "Bo4" | "Bo4" | "Bo4"
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "Box" | "Box" | "Box" | "Box" | "Box"
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter"
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "Bn4" | "Bn4" | "Bn4" | "Bn4" | "Bn4"
    "Bn4" | "Bn4" | "Bn4" | "Bn4" | "Bn4"
    "Dn4Bn4" | "Dn4Bn4" | "Dn4Bn4" | "Dn4Bn4" | "Dn4Bn4"
    "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter"
    "Dn4Bn4" | "Dn4Bn4" | "Dn4Bn4" | "Dn4Bn4" | "Dn4Bn4"
    "Bn4" | "Bn4" | "Bn4" | "Bn4" | "Bn4"
    "Bn4" | "Bn4" | "Bn4" | "Bn4" | "Bn4"
    "Bn4" | "Bn4" | "Bn4" | "Bn4" | "Bn4"
    "Bn4" | "Bn4" | "Bn4" | "Bn4" | "Bn4"
    "Bn4" | "Bn4" | "Bn4" | "Bn4" | "Bn4"
    "Bn4" | "Bn4" | "Bn4" | "Bn4" | "Bn4"
    "Bn4" | "Bn4" | "Bn4" | "Bn4" | "Bn4"
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "Bnx" | "Bnx" | "Bnx" | "Bnx" | "Bnx"
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter"
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "int4" | "int4" | "int4" | "int4" | "int4"
    "int4" | "int4" | "int4" | "int4" | "int4"
    "int4" | "int4" | "int4" | "int4" | "int4"
    "int4" | "int4" | "int4" | "int4" | "int4"
    "int4" | "int4" | "int4" | "int4" | "int4"
    "int4" | "int4" | "int4" | "int4" | "int4"
    "int4" | "int4" | "int4" | "int4" | "int4"
    "int4" | "int4" | "int4" | "int4" | "int4"
    "int4" | "int4" | "int4" | "int4" | "int4"
    "int4" | "int4" | "int4" | "int4" | "int4"
    "int4" | "int4" | "int4" | "int4" | "int4"
    "int4" | "int4" | "int4" | "int4" | "int4"
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "strx" | "strx" | "strx" | "strx" | "strx"
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return"
    "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return"
    "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return"
    "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return"
    "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return"
    "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return"
    "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return"
    "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return"
    "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return"
    "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return"
    "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return"
    "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return" | "DIED X::TypeCheck::Return"
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter"
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter"
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    5 | 5 | 5 | 5 | 5
    5 | 5 | 5 | 5 | 5
    5 | 5 | 5 | 5 | 5
    5 | 5 | 5 | 5 | 5
    5 | 5 | 5 | 5 | 5
    5 | 5 | 5 | 5 | 5
    5 | 5 | 5 | 5 | 5
    5 | 5 | 5 | 5 | 5
    5 | 5 | 5 | 5 | 5
    5 | 5 | 5 | 5 | 5
    5 | 5 | 5 | 5 | 5
    5 | 5 | 5 | 5 | 5
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter"
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter"
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "4c" | "4c" | "4c" | "4c" | "4c"
    "4c" | "4c" | "4c" | "4c" | "4c"
    "4c" | "4c" | "4c" | "4c" | "4c"
    "4c" | "4c" | "4c" | "4c" | "4c"
    "4c" | "4c" | "4c" | "4c" | "4c"
    "4c" | "4c" | "4c" | "4c" | "4c"
    "4c" | "4c" | "4c" | "4c" | "4c"
    "4c" | "4c" | "4c" | "4c" | "4c"
    "4c" | "4c" | "4c" | "4c" | "4c"
    "4c" | "4c" | "4c" | "4c" | "4c"
    "4c" | "4c" | "4c" | "4c" | "4c"
    "4c" | "4c" | "4c" | "4c" | "4c"
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "xc" | "xc" | "xc" | "xc" | "xc"
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter"
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    8 | 8 | 8 | 8 | 8
    8 | 8 | 8 | 8 | 8
    8 | 8 | 8 | 8 | 8
    8 | 8 | 8 | 8 | 8
    8 | 8 | 8 | 8 | 8
    8 | 8 | 8 | 8 | 8
    8 | 8 | 8 | 8 | 8
    8 | 8 | 8 | 8 | 8
    8 | 8 | 8 | 8 | 8
    8 | 8 | 8 | 8 | 8
    8 | 8 | 8 | 8 | 8
    8 | 8 | 8 | 8 | 8
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "small" | "small" | "small" | "small" | "small"
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter"
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    5 | 5 | 5 | 5 | 5
    5 | 5 | 5 | 5 | 5
    5 | 5 | 5 | 5 | 5
    5 | 5 | 5 | 5 | 5
    5 | 5 | 5 | 5 | 5
    5 | 5 | 5 | 5 | 5
    5 | 5 | 5 | 5 | 5
    5 | 5 | 5 | 5 | 5
    5 | 5 | 5 | 5 | 5
    5 | 5 | 5 | 5 | 5
    5 | 5 | 5 | 5 | 5
    5 | 5 | 5 | 5 | 5
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "DIED X::Str::Numeric" | "DIED X::Str::Numeric" | "DIED X::Str::Numeric" | "DIED X::Str::Numeric" | "DIED X::Str::Numeric"
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter"
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "strzint3arr2int1" | "strzint3arr2int1" | "strzint3arr2int1" | "strzint3arr2int1" | "strzint3arr2int1"
    "num1" | "num1" | "num1" | "num1" | "num1"
    "int1" | "int1" | "int1" | "int1" | "int1"
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "1/3" | "1/3" | "1/3" | "1/3" | "1/3"
    "1/7" | "1/7" | "1/7" | "1/7" | "1/7"
    "1/8" | "1/8" | "1/8" | "1/8" | "1/8"
    "2/3" | "2/3" | "2/3" | "2/3" | "2/3"
    "1/9" | "1/9" | "1/9" | "1/9" | "1/9"
    2 | 2 | 2 | 2 | 2
    "DIED X::Parameter::RW" | "DIED X::Parameter::RW" | "DIED X::Parameter::RW" | "DIED X::Parameter::RW" | "DIED X::Parameter::RW"
    2 | 2 | 2 | 2 | 2
    9 | 9 | 9 | 9 | 9
    "2[1, 2]" | "2[1, 2]" | "2[1, 2]" | "2[1, 2]" | "2[1, 2]"
    "2[1, 2]" | "2[1, 2]" | "2[1, 2]" | "2[1, 2]" | "2[1, 2]"
    "0[]" | "0[]" | "0[]" | "0[]" | "0[]"
    6 | 7 | 8 | 9 | 10
    10 | 10 | 10 | 10 | 10
    10 | 11 | 12 | 13 | 14
    15 | 16 | 17 | 18 | 19
    20 | 20 | 20 | 20 | 20
    1 | 2 | 3 | 4 | 5
    "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch" | "DIED dispatch"
    "s1" | "s1" | "s1" | "s1" | "s1"
    "s1" | "s1" | "s1" | "s1" | "s1"
    "type" | "type" | "type" | "type" | "type"
    "inst" | "inst" | "inst" | "inst" | "inst"
    "type" | "type" | "type" | "type" | "type"
    "type" | "type" | "type" | "type" | "type"
    20 | 20 | 20 | 20 | 20
    3 | 3 | 3 | 3 | 3
    1 | 2 | 3 | 4 | 5
    6 | 7 | 8 | 9 | 10
    11 | 12 | 13 | 14 | 15
    Bool::False | Bool::False | Bool::False | Bool::False | Bool::False
    "w3" | "w3" | "w3" | "w3" | "w3"
    "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter" | "DIED X::TypeCheck::Binding::Parameter"
    "rm1D" | "rm1D" | "rm1D" | "rm1D" | "rm1D"
    "rm1D" | "rm1D" | "rm1D" | "rm1D" | "rm1D"
    "rm1D" | "rm1D" | "rm1D" | "rm1D" | "rm1D"
    "role" | "role" | "role" | "role" | "role"
    3 | 3 | 3 | 3 | 3
    "B3-1-5" | "B3-1-5" | "B3-1-5" | "B3-1-5" | "B3-1-5"
    "B3-1-2" | "B3-1-2" | "B3-1-2" | "B3-1-2" | "B3-1-2"
    "B3-7-5" | "B3-7-5" | "B3-7-5" | "B3-7-5" | "B3-7-5"
    "B2-7-8" | "B2-7-8" | "B2-7-8" | "B2-7-8" | "B2-7-8"
    "B3-1-5" | "B3-1-5" | "B3-1-5" | "B3-1-5" | "B3-1-5"
    $("B3-1-1", "B3-1-2", "B3-1-3") | $("B3-1-1", "B3-1-2", "B3-1-3") | $("B3-1-1", "B3-1-2", "B3-1-3") | $("B3-1-1", "B3-1-2", "B3-1-3") | $("B3-1-1", "B3-1-2", "B3-1-3")
    "B3-1-1" | "B3-1-1" | "B3-1-1" | "B3-1-1" | "B3-1-1"
    "cm1" | "cm1" | "cm1" | "cm1" | "cm1"
    "B3-1-5" | "B3-1-5" | "B3-1-5" | "B3-1-5" | "B3-1-5"
    "B3-1-5" | "B3-1-5" | "B3-1-5" | "B3-1-5" | "B3-1-5"
    "m2" | "m2" | "m2" | "m2" | "m2"
    $("B3-0-5", "B3-1-5", "B3-2-5") | $("B3-0-5", "B3-1-5", "B3-2-5") | $("B3-0-5", "B3-1-5", "B3-2-5") | $("B3-0-5", "B3-1-5", "B3-2-5") | $("B3-0-5", "B3-1-5", "B3-2-5")
    $("Do0", "Do1", "Do2") | $("Do0", "Do1", "Do2") | $("Do0", "Do1", "Do2") | $("Do0", "Do1", "Do2") | $("Do0", "Do1", "Do2")
    $("Bo0", "Bo1", "Bo2") | $("Bo0", "Bo1", "Bo2") | $("Bo0", "Bo1", "Bo2") | $("Bo0", "Bo1", "Bo2") | $("Bo0", "Bo1", "Bo2")
    "WBo1" | "WBo1" | "WBo1" | "WBo1" | "WBo1"
    "WBo1" | "WBo1" | "WBo1" | "WBo1" | "WBo1"
    "B3-1-5" | "B3-1-5" | "B3-1-5" | "B3-1-5" | "B3-1-5"
    END

say '1..' ~ @expected.elems;
for @expected.kv -> $i, $want {
    my $same = (@got[$i] // '') eq $want;
    say ($same ?? 'ok ' !! 'not ok '), $i + 1, ' - method object call ', $i + 1;
    note "# got  @got[$i]\n# want $want" unless $same;
}
