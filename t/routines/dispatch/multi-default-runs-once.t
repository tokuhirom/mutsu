use Test;

# A multi candidate is chosen by checking the default of an omitted parameter
# against its `where` clause or subset type; the call then binds that very
# value, so the default and the clause run once per call (#23892).
plan 45;

is (do { my @GOT; my $n = 0; multi f1(Int :$c where { $n++; True } = 3) { $c }; f1(); @GOT.push: ($n).gist; @GOT.join("|") }).raku,
    Q｢"1"｣;
is (do { my @GOT; my $m = 0; multi g2(Int $c where { True } = $m++) { $c }; @GOT.push: (g2()).gist; @GOT.push: (g2()).gist; @GOT.push: ($m).gist; @GOT.join("|") }).raku,
    Q｢"0|1|2"｣;
is (do { my @GOT; my $m = 0; multi g3(Int :$c where { True } = $m++) { $c }; @GOT.push: (g3()).gist; @GOT.push: (g3()).gist; @GOT.push: ($m).gist; @GOT.join("|") }).raku,
    Q｢"0|1|2"｣;
is (do { my @GOT; my $m = 0; subset Sm of Int where * >= 0; multi g4(Sm $c = $m++) { $c }; @GOT.push: (g4()).gist; @GOT.push: (g4()).gist; @GOT.push: ($m).gist; @GOT.join("|") }).raku,
    Q｢"0|1|2"｣;
is (do { my @GOT; my $m = 0; subset S5 of Int where * >= 0; multi g5(S5 :$c = $m++) { $c }; @GOT.push: (g5()).gist; @GOT.push: (g5()).gist; @GOT.push: ($m).gist; @GOT.join("|") }).raku,
    Q｢"0|1|2"｣;
is (do { my @GOT; my $m = 0; multi g6(Int $c = $m++) { $c }; @GOT.push: (g6()).gist; @GOT.push: (g6()).gist; @GOT.push: ($m).gist; @GOT.join("|") }).raku,
    Q｢"0|1|2"｣;
is (do { my @GOT; multi g7(Str $c, $d where { True } = $c ~ "!") { $d }; @GOT.push: (g7("a")).gist; @GOT.join("|") }).raku,
    Q｢"a!"｣;
is (do { my @GOT; multi g8(Str $c, :$d where { True } = $c ~ "!") { $d }; @GOT.push: (g8("a")).gist; @GOT.join("|") }).raku,
    Q｢"a!"｣;
is (do { my @GOT; multi g9(Str :$c, :$d where { True } = $c ~ "!") { $d }; @GOT.push: (g9(c => "a")).gist; @GOT.join("|") }).raku,
    Q｢"a!"｣;
is (do { my @GOT; my $m = 0; multi g10(:$c = $m++, :$d where { True } = $c + 10) { "$c $d" }; @GOT.push: (g10()).gist; @GOT.push: (g10()).gist; @GOT.push: ($m).gist; @GOT.join("|") }).raku,
    Q｢"0 10|1 11|2"｣;
is (do { my @GOT; my $m = 0; class C11 { multi method g(Int $c where { True } = $m++) { $c } }; @GOT.push: (C11.g).gist; @GOT.push: (C11.g).gist; @GOT.push: ($m).gist; @GOT.join("|") }).raku,
    Q｢"0|1|2"｣;
is (do { my @GOT; my $m = 0; class C12 { multi method g(Int :$c where { True } = $m++) { $c } }; @GOT.push: (C12.g).gist; @GOT.push: (C12.g).gist; @GOT.push: ($m).gist; @GOT.join("|") }).raku,
    Q｢"0|1|2"｣;
is (do { my @GOT; my $m = 0; multi g13(Int $c where { True } = $m++) { $c }; multi g13(Str $c) { $c }; @GOT.push: (g13()).gist; @GOT.push: (g13("a")).gist; @GOT.push: (g13()).gist; @GOT.push: ($m).gist; @GOT.join("|") }).raku,
    Q｢"0|a|1|2"｣;
is (do { my @GOT; my $m = 0; multi g14(Int $c where { $_ > 5 } = $m++) { "a$c" }; multi g14() { "b" }; @GOT.push: (g14()).gist; @GOT.push: ($m).gist; @GOT.join("|") }).raku,
    Q｢"b|1"｣;
is (do { my @GOT; my $m = 0; multi g15(Int $c where { True } = $m++) { $c > 3 ?? $c !! g15() }; @GOT.push: (g15()).gist; @GOT.push: ($m).gist; @GOT.join("|") }).raku,
    Q｢"4|5"｣;
is (do { my @GOT; my $m = 0; multi g16(Int $c where { True } = ($m++ < 3 ?? g16() !! 9)) { $c }; @GOT.push: (g16()).gist; @GOT.push: ($m).gist; @GOT.join("|") }).raku,
    Q｢"9|4"｣;
is (do { my @GOT; my $m = 0; multi g17($x, Int $c where { True } = $m++) { "a$c" }; multi g17(Int $x, Int $c where { True } = $m++) { my $r = nextsame; }; @GOT.push: (g17(1)).gist; @GOT.push: ($m).gist; @GOT.join("|") }).raku,
    Q｢"a1|2"｣;
is (do { my @GOT; my $m = 0; multi g18(@c where { True } = [$m++]) { @c.push(5); @c }; @GOT.push: (g18()).gist; @GOT.push: (g18()).gist; @GOT.push: ($m).gist; @GOT.join("|") }).raku,
    Q｢"[0 5]|[1 5]|2"｣;
is (do { my @GOT; my $m = 0; multi g19($c is copy where { True } = $m++) { $c += 10; $c }; @GOT.push: (g19()).gist; @GOT.push: (g19()).gist; @GOT.push: ($m).gist; @GOT.join("|") }).raku,
    Q｢"10|11|2"｣;
is (do { my @GOT; my $m = 0; multi g20(Int $c where { $m++; True }) { $c }; g20(4); @GOT.push: ($m).gist; @GOT.join("|") }).raku,
    Q｢"1"｣;
is (do { my @GOT; my $m = 0; sub g21(Int $c where { True } = $m++) { $c }; @GOT.push: (g21()).gist; @GOT.push: (g21()).gist; @GOT.push: ($m).gist; @GOT.join("|") }).raku,
    Q｢"0|1|2"｣;
is (do { my @GOT; my $m = 0; multi g22(Int $c where { True } = $m++, Int $d where { True } = $m++) { "$c $d" }; @GOT.push: (g22()).gist; @GOT.push: (g22(5)).gist; @GOT.push: ($m).gist; @GOT.join("|") }).raku,
    Q｢"0 1|5 2|3"｣;
is (do { my @GOT; my $m = 0; my &c; multi g23(Int $c where { True } = $m++) { $c }; my @k = &g23.cando(\()); @GOT.push: (@k[0]()).gist; @GOT.push: ($m).gist; @GOT.join("|") }).raku,
    Q｢"1|2"｣;
is (do { my @GOT; my $m = 0; proto g24(|) {*}; multi g24(Int $c where { True } = $m++) { $c }; @GOT.push: (g24()).gist; @GOT.push: ($m).gist; @GOT.join("|") }).raku,
    Q｢"0|1"｣;
is (do { my @GOT; my $m = 0; proto g25(|) { {*} + 100 }; multi g25(Int $c where { True } = $m++) { $c }; @GOT.push: (g25()).gist; @GOT.push: ($m).gist; @GOT.join("|") }).raku,
    Q｢"100|1"｣;
is (do { my @GOT; my $m = 0; multi g26(Int(Str) $c where { True } = ($m++).Str) { $c }; @GOT.push: (g26().raku).gist; @GOT.push: ($m).gist; @GOT.join("|") }).raku,
    Q｢"0|1"｣;
is (do { my @GOT; my $m = 0; multi g27(Int $c where { True } = $m++) { $c }; my &r = &g27; @GOT.push: (r()).gist; @GOT.push: ($m).gist; @GOT.join("|") }).raku,
    Q｢"0|1"｣;
is (do { my @GOT; my $m = 0; multi g28(Int $c where { True } = $m++) { $c }; @GOT.push: (g28() for ^3).gist; @GOT.push: ($m).gist; @GOT.join("|") }).raku,
    Q｢"(0 1 2)|3"｣;
is (do { my @GOT; my $m = 0; multi g29(:$a where { $m++; True } = 1, :$b where { $m++; True } = 2) { "$a$b" }; @GOT.push: (g29()).gist; @GOT.push: ($m).gist; @GOT.join("|") }).raku,
    Q｢"12|2"｣;
is (do { my @GOT; my $m = 0; multi g30(Int :$c where { $m++; True }) { $c }; @GOT.push: (g30(c => 4)).gist; @GOT.push: ($m).gist; @GOT.join("|") }).raku,
    Q｢"4|1"｣;
is (do { my @GOT; my $m = 0; class C31 { method m($x where { $m++; True } = 1) { $x } }; @GOT.push: (C31.m).gist; @GOT.push: ($m).gist; @GOT.join("|") }).raku,
    Q｢"1|1"｣;
is (do { my @GOT; my $m = 0; class C32 { has $.v = 7; multi method m($x where { True } = $!v + $m++) { $x } }; @GOT.push: (C32.new.m).gist; @GOT.push: ($m).gist; @GOT.join("|") }).raku,
    Q｢"7|1"｣;
is (do { my @GOT; module M33 { our proto f(|) {*}; multi f(Int $c) { } }; try M33::f("a"); @GOT.push: ($!.message).gist; @GOT.join("|") }).raku,
    Q｢"Cannot resolve caller f(Str:D); none of these signatures matches:\n    (Int \$c)"｣;
is (do { my @GOT; subset S34 of Int where * >= 0; multi g34(S34 :$c = -1) { "neg" }; multi g34(:$d) { "other" }; @GOT.push: (g34()).gist; @GOT.join("|") }).raku,
    Q｢"other"｣;
is (do { my @GOT; subset S35 of Int where * >= 0; multi g35(Int $a, S35 $b = $a + 1) { "a$b" }; multi g35(Int $a) { "b$a" }; @GOT.push: (g35(3)).gist; @GOT.push: (g35(-5)).gist; @GOT.join("|") }).raku,
    Q｢"a4|b-5"｣;
is (do { my @GOT; my $n = 0; multi g36(Int $c? where { $n++; True }) { "x" }; @GOT.push: (g36()).gist; @GOT.push: ($n).gist; @GOT.join("|") }).raku,
    Q｢"x|1"｣;
is (do { my @GOT; my $n = 0; multi g37(Int :$c where { $n++; True }) { "x" }; @GOT.push: (g37()).gist; @GOT.push: ($n).gist; @GOT.join("|") }).raku,
    Q｢"x|1"｣;
is (do { my @GOT; my $m = 0; multi g38(Int $c where { True } = $m++) { $c }; &g38.cando(\()); &g38.cando(\()); @GOT.push: (&g38.candidates[0]()).gist; @GOT.push: ($m).gist; @GOT.join("|") }).raku,
    Q｢"2|3"｣;
is (do { my @GOT; my $m = 0; class C39 { multi method g(Int $c where { True } = $m++) { "p$c" } }; class D39 is C39 { multi method g(Int $c where { True } = $m++) { "c$c " ~ callsame } }; @GOT.push: (D39.g).gist; @GOT.push: (D39.g).gist; @GOT.push: ($m).gist; @GOT.join("|") }).raku,
    Q｢"c0 p1|c2 p3|4"｣;
is (do { my @GOT; my $m = 0; multi g40(Str $c where { .chars > 0 } = "a" x ++$m) { "$c $c" }; multi g40(Int $c) { $c }; @GOT.push: (g40() for ^2).gist; @GOT.push: (g40(3)).gist; @GOT.push: ($m).gist; @GOT.join("|") }).raku,
    Q｢"(a a aa aa)|3|2"｣;
is (do { my @GOT; multi g41($c where / (\d+) / = "ab12") { "$0" }; @GOT.push: (g41()).gist; @GOT.push: (g41("z9")).gist; @GOT.join("|") }).raku,
    Q｢"12|9"｣;
is (do { my @GOT; my $m = 0; multi g42(Int $c where { $c == $c } = $m++) { $c }; @GOT.push: (g42()).gist; @GOT.push: ($m).gist; @GOT.join("|") }).raku,
    Q｢"0|1"｣;
is (do { my @GOT; my $c = 5; multi g43(Int $c where { !$c.defined } = $c) { $c.raku }; @GOT.push: (g43()).gist; @GOT.join("|") }).raku,
    Q｢"Int"｣;
is (do { my @GOT; my $m = 0; multi g44(:x($c) where { True } = $m++) { $c }; @GOT.push: (g44()).gist; @GOT.push: (g44(x => 9)).gist; @GOT.push: ($m).gist; @GOT.join("|") }).raku,
    Q｢"0|9|1"｣;
is (do { my @GOT; my $m = 0; multi g45(Int $c where { True } = $m++ --> Str) { "r$c" }; @GOT.push: (g45()).gist; my @r = (^3).map({ g45() }); @GOT.push: (@r).gist; @GOT.push: ($m).gist; @GOT.join("|") }).raku,
    Q｢"r0|[r1 r2 r3]|4"｣;
