use Test;

# A routine of a module reads the variables of the file, not those of the block
# that calls it (#25924). Each block below is a program of its own.

my @got;
sub out(|c) { @got.push: c.list.map(*.gist).join }
plan 1;

my $z = 3;
module M1 { our sub g2 { $z }; our sub w { $z++; $z }; our sub n { sub ii { $z }; ii }; our sub d($p = $z) { $p }; our sub c { (-> { $z })() }; our sub wh($a where { $a != $z }) { "ok" }; our sub in { EVAL q[$z] } }
class C1 { method m { $z }; our sub s { $z }; method d($p = $z) { $p } }
sub plain { $z }
{ my $z = 600; out (M1::g2(), M1::w(), M1::n(), M1::d(), M1::c(), (try M1::wh(600)) // "no", M1::in(), C1.m, C1::s(), C1.d, plain) }
for 1 -> $k { my $z = 601; out (M1::g2(), M1::n(), M1::d(), C1.m, plain) }
sub caller1 { my $z = 602; (M1::g2(), M1::n(), M1::d(), M1::w(), C1.m, plain) }; out caller1;
if 5 -> $z { out (M1::g2(), M1::n(), M1::d(), M1::w(), $z) }
{ my $z = 7; M1::w(); out $z }
{ my $f = &M1::g2; my $z = 8; out $f(), " ", [1].map({ M1::g2() }) }
out $z;

is-deeply @got, [
    '(3 4 4 4 4 ok 4 4 4 4 4)',
    '(4 4 4 4 4)',
    '(4 4 4 5 5 5)',
    '(5 5 5 6 5)',
    '7',
    '7 (7)',
    '7',
];
