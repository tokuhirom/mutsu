use Test;

# A routine of a module reads the variables of the file, not those of the block
# that calls it (#25924). Each block below is a program of its own.

my @got;
sub out(|c) { @got.push: c.list.map(*.gist).join }
plan 1;

my $z = 3; my @z = 1,2; my %z = a => 1; my &z = { "outer" };
module M { our sub f { $z }; our sub g { @z.elems ~ %z.elems ~ z() }; our sub b { my $n = 9; $z := $n }; our proto mm(|) {*}; multi mm(Int $x) { $x + $z }; multi mm(Str $x) { $x ~ $z }; my sub priv { $z }; our sub q { priv } }
{ my $z = 600; my @z = 1..9; my %z; my &z = { "inner" }; out M::f, M::g, M::mm(1), M::mm("a"), M::q; }
$z := 7; { my $z = 600; out M::f, M::mm(1), M::q; }
M::b; out $z; { my $z = 600; out M::f; }
class C { our sub f { $z }; our sub b { $z := 11 } }
my $zz = 8; $z := $zz;  { my $z = 600; out C::f; }; C::b; out $z; { my $z = 5; out C::f, M::f }
my $y = 1; module N { my $y = 2; our sub f { $y++; $y }; module O { our $w = 4; our sub f { $y ~ $z ~ $w } } }
{ my $y = 50; my $z = 51; my $w = 52; out N::f, N::O::f; }
for 1..2 { my $q = $_; module P { our sub f { $q } }; { my $q = 88; out P::f } }
{ my $r = 5; module Q { our sub f { $r++; $r } }; { my $r = 77; out Q::f, $r } }; { my $r = 78; out Q::f }
my $u; module U { our sub f { $u //= 5; $u } }; { my $u = 1; out U::f, $u }; out $u;
module W { our $v = 1; our sub f { $v++; $v ~ $z } }; { my $v = 9; my $z = 8; out W::f, $v }; out $W::v;
my Int $t = 4; module T { our sub f($x) { $t = $x } }; { my $t = "a"; out (try T::f("x")) // "no", T::f(6), $t }; out $t;
my $s = 5; module S { our &c = { $s++; $s }; our sub ret { sub { $s } }; our sub gg { gather { take $s } } }; { my $s = 40; out S::c(), S::ret()(), S::gg() }

is-deeply @got, [
    '321outer4a33',
    '787',
    '9',
    '9',
    '8',
    '11',
    '1111',
    '33114',
    '1',
    '2',
    '677',
    '7',
    '51',
    '5',
    '2119',
    '2',
    'no6a',
    '6',
    '66(6)',
];
