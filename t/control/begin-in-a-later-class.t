use Test;
use MONKEY-SEE-NO-EVAL;

# A `BEGIN` in the body of a class, role or module that names a variable of the
# file leaves the variable alone: the types declared ahead of it read and write
# the same one, and it takes its run-time value (#25999). Every program here is
# the file's own code, since the bug is in what a file's `BEGIN`s leave behind.

my @got;
sub out(|values) { @got.push: values.list.map(*.gist).join }
sub shows(Str $program, *@expected) {
    is-deeply @got.splice.List, @expected.List, $program;
}

plan 74;

class B1 { my $w = 4; { my $z1; BEGIN { $z1 = 3; $w = 5 };
out $z1;
out $w } };
shows Q«class B1 { my $w = 4; { my $z1; BEGIN { $z1 = 3; $w = 5 }; say $z1; say $w } }»,
    '3', '4';

class B2 { { my $z2 = 2; constant k = $z2.defined;
out $z2 } };
shows Q«class B2 { { my $z2 = 2; constant k = $z2.defined; say $z2 } }»,
    '2';

module B3 { { my $z3 = 2; BEGIN $z3.defined;
out $z3 } };
shows Q«module B3 { { my $z3 = 2; BEGIN $z3.defined; say $z3 } }»,
    '2';

my $y4 = 1; my $z4 = 200;
class B4 { constant k = ($z4, $y4).elems }; $z4++;
class C4 { constant k = $z4.defined; method m { $z4++ } };
out $z4; C4.m;
out $z4, $y4;
shows Q«my $y4 = 1; my $z4 = 200; class B4 { constant k = ($z4, $y4).elems }; $z4++; class C4 { constant k = $z4.defined; method m { $z4++ } }; say $z4; C4.m; say $z4, $y4»,
    '201', '2021';

my $z5 = 'b';
grammar G { token TOP { a $z5 } };
class B5 { BEGIN { $z5 } };
out so G.parse('ab'); $z5 = 'c';
out so G.parse('ac');
shows Q«my $z5 = 'b'; grammar G { token TOP { a $z5 } }; class B5 { BEGIN { $z5 } }; say so G.parse('ab'); $z5 = 'c'; say so G.parse('ac')»,
    'True', 'True';

my $z6 = 1;
class B6 { my $w;
for 1, 2 { constant k = ($z6 = 7); $w = 5; BEGIN $w = 8;
out $z6;
out $w } };
out $z6;
shows Q«my $z6 = 1; class B6 { my $w; for 1, 2 { constant k = ($z6 = 7); $w = 5; BEGIN $w = 8; say $z6; say $w } }; say $z6»,
    '1', '5', '1', '5', '1';

my $z7 = 200;
class A7 { has $.a = $z7 };
class B7 { BEGIN { $z7 } };
out A7.new.a;
shows Q«my $z7 = 200; class A7 { has $.a = $z7 }; class B7 { BEGIN { $z7 } }; say A7.new.a»,
    '200';

my $z8 = 200;
class A8 { has $.a = $z8; method m($p = $z8) { $p } };
class B8 { BEGIN { $z8 } };
out A8.new.a;
out A8.m;
shows Q«my $z8 = 200; class A8 { has $.a = $z8; method m($p = $z8) { $p } }; class B8 { BEGIN { $z8 } }; say A8.new.a; say A8.m»,
    '200', '200';

my $z9 = 200;
class A9 { method g2 { $z9 } };
class B9 { BEGIN { $z9 } };
class C9 { method g2 { $z9 } };
out A9.g2;
shows Q«my $z9 = 200; class A9 { method g2 { $z9 } }; class B9 { BEGIN { $z9 } }; class C9 { method g2 { $z9 } }; say A9.g2»,
    '200';

my $z10 = 200;
class A10 { method g2 { $z10 } };
class B10 { BEGIN { $z10 } };
role R10 { method r { $z10 } };
class D10 does R10 {};
out A10.g2;
shows Q«my $z10 = 200; class A10 { method g2 { $z10 } }; class B10 { BEGIN { $z10 } }; role R10 { method r { $z10 } }; class D10 does R10 {}; say A10.g2»,
    '200';

my $z11 = 200;
class A11 { method g2 { $z11 } };
class B11 { BEGIN { $z11 } }; sub s11 { $z11 };
out A11.g2;
shows Q«my $z11 = 200; class A11 { method g2 { $z11 } }; class B11 { BEGIN { $z11 } }; sub s11 { $z11 }; say A11.g2»,
    '200';

my $z12 = 200;
class A12 { method g2 { $z12 } }; my &s12 = { $z12 };
class B12 { BEGIN { $z12 } };  out A12.g2;
out s12();
shows Q«my $z12 = 200; class A12 { method g2 { $z12 } }; my &s12 = { $z12 }; class B12 { BEGIN { $z12 } };  say A12.g2; say s12()»,
    '200', '200';

my $z13 = 200;
class A13 { method g2 { $z13 } }; sub s13 { $z13 };
class B13 { BEGIN { $z13 } };  out A13.g2;
out s13;
shows Q«my $z13 = 200; class A13 { method g2 { $z13 } }; sub s13 { $z13 }; class B13 { BEGIN { $z13 } };  say A13.g2; say s13»,
    '200', '200';

my $z14 = 200;
class A14 { method m is rw { $z14 } };
class B14 { BEGIN { $z14 } }; A14.m = 6;
out $z14;
shows Q«my $z14 = 200; class A14 { method m is rw { $z14 } }; class B14 { BEGIN { $z14 } }; A14.m = 6; say $z14»,
    '6';

my $z15 = 200;
class A15 { method m { $z15 } };
class B15 { BEGIN { $z15 } }; await start { $z15 = 9 };
out A15.m;
out await start { A15.m };
shows Q«my $z15 = 200; class A15 { method m { $z15 } }; class B15 { BEGIN { $z15 } }; await start { $z15 = 9 }; say A15.m; say await start { A15.m }»,
    '9', '9';

my $z16 = 200;
class A16 { method m { $z16 } };
class B16 { BEGIN { $z16 } };
for 1..2 { $z16++;
out A16.m };
shows Q«my $z16 = 200; class A16 { method m { $z16 } }; class B16 { BEGIN { $z16 } }; for 1..2 { $z16++; say A16.m }»,
    '201', '202';

my $z17 = 200;
class A17 { method m { $z17 } };
class B17 { BEGIN { $z17 } };
for 1..2 { my $z17 = 8;
out A17.m }; my &f17 = { $z17++ }; f17;
out A17.m;
shows Q«my $z17 = 200; class A17 { method m { $z17 } }; class B17 { BEGIN { $z17 } }; for 1..2 { my $z17 = 8; say A17.m }; my &f17 = { $z17++ }; f17; say A17.m»,
    '200', '200', '201';

my $z18 = 200;
class A18 { method m { $z18 } };
class B18 { BEGIN { A18.m }; BEGIN { $z18 } };
out A18.m;
shows Q«my $z18 = 200; class A18 { method m { $z18 } }; class B18 { BEGIN { A18.m }; BEGIN { $z18 } }; say A18.m»,
    '200';

my $z19 = 200;
class A19 { method m { $z19 } };
class B19 { class C19 { BEGIN { $z19 } } };
out A19.m;
shows Q«my $z19 = 200; class A19 { method m { $z19 } }; class B19 { class C19 { BEGIN { $z19 } } }; say A19.m»,
    '200';

my $z20 = 200;
class A20 { method m { $z20 } };
class B20 { sub h { $z20 }; BEGIN { h } };
out A20.m;
shows Q«my $z20 = 200; class A20 { method m { $z20 } }; class B20 { sub h { $z20 }; BEGIN { h } }; say A20.m»,
    '200';

my $z21 = 200;
class A21 { method m { $z21++ } };
class B21 { BEGIN { $z21 = 7 } };
out A21.m;
out $z21;
shows Q«my $z21 = 200; class A21 { method m { $z21++ } }; class B21 { BEGIN { $z21 = 7 } }; say A21.m; say $z21»,
    '200', '201';

my $z22 = 200;
class A22 { method m { $z22++ } };
class B22 { BEGIN { $z22 } };
out A22.m;
out $z22; $z22 = 5;
out A22.m;
out $z22;
shows Q«my $z22 = 200; class A22 { method m { $z22++ } }; class B22 { BEGIN { $z22 } }; say A22.m; say $z22; $z22 = 5; say A22.m; say $z22»,
    '200', '201', '5', '6';

my $z23 = 200;
class A23 { method m { $z23++ } };
class B23 { BEGIN { sub q { $z23 } } };
out A23.m;
out $z23;
shows Q«my $z23 = 200; class A23 { method m { $z23++ } }; class B23 { BEGIN { sub q { $z23 } } }; say A23.m; say $z23»,
    '200', '201';

my $z24 = 200;
class A24 { method m { $z24++ } };
class B24 { class D24 { BEGIN { $z24 } } };
out A24.m;
out $z24;
shows Q«my $z24 = 200; class A24 { method m { $z24++ } }; class B24 { class D24 { BEGIN { $z24 } } }; say A24.m; say $z24»,
    '200', '201';

my $z25 = 200;
class A25 { method m { $z25++ } };
class B25 { constant k = $z25.defined };
out A25.m;
out $z25;
out B25::k;
shows Q«my $z25 = 200; class A25 { method m { $z25++ } }; class B25 { constant k = $z25.defined }; say A25.m; say $z25; say B25::k»,
    '200', '201', 'False';

my $z26 = 200;
class A26 { method m { EVAL q[$z26] } };
class B26 { BEGIN { $z26 } };
out A26.m;
shows Q«my $z26 = 200; class A26 { method m { EVAL q[$z26] } }; class B26 { BEGIN { $z26 } }; say A26.m»,
    '200';

my $z27 = 200;
class A27 { method m { { $z27++ }(); $z27 } };
class B27 { BEGIN { $z27++ } };
out A27.m;
out $z27;
shows Q«my $z27 = 200; class A27 { method m { { $z27++ }(); $z27 } }; class B27 { BEGIN { $z27++ } }; say A27.m; say $z27»,
    '201', '201';

my $z28 = 200;
class A28 { method m($x = $z28) { $x } };
class B28 { BEGIN { $z28 } };
out A28.m;
shows Q«my $z28 = 200; class A28 { method m($x = $z28) { $x } }; class B28 { BEGIN { $z28 } }; say A28.m»,
    '200';

my $z29 = 200;
class A29 { my $q = 5; method m { $z29 + $q } };
class B29 { BEGIN { $z29 } };
out A29.m;
out A29.m;
shows Q«my $z29 = 200; class A29 { my $q = 5; method m { $z29 + $q } }; class B29 { BEGIN { $z29 } }; say A29.m; say A29.m»,
    '205', '205';

my $z30 = 200;
class A30 { our sub g { $z30++ } };
class B30 { BEGIN { $z30 } };
out A30::g;
out $z30;
shows Q«my $z30 = 200; class A30 { our sub g { $z30++ } }; class B30 { BEGIN { $z30 } }; say A30::g; say $z30»,
    '200', '201';

my $z31 = 200;
class A31 { our sub g1 { $z31 } };
class B31 { BEGIN { $z31 = 7 } };
out A31::g1; $z31 = 8;
out A31::g1;
shows Q«my $z31 = 200; class A31 { our sub g1 { $z31 } }; class B31 { BEGIN { $z31 = 7 } }; say A31::g1; $z31 = 8; say A31::g1»,
    '200', '8';

my $z32 = 200;
class A32 { our sub g1 { $z32++ } };
class B32 { BEGIN { $z32 } };
out A32::g1;
out $z32;
shows Q«my $z32 = 200; class A32 { our sub g1 { $z32++ } }; class B32 { BEGIN { $z32 } }; say A32::g1; say $z32»,
    '200', '201';

my $z33 = 200;
class B33 { class C33 { constant k = $z33.defined } };
out $z33;
out B33::C33::k;
shows Q«my $z33 = 200; class B33 { class C33 { constant k = $z33.defined } }; say $z33; say B33::C33::k»,
    '200', 'False';

my $z34 = 200;
class B34 { constant k = $z34.defined };
out $z34;
shows Q«my $z34 = 200; class B34 { constant k = $z34.defined }; say $z34»,
    '200';

my $z35 = 200;
class B35 { constant k = do { $z35 = 4; 5 } };
out $z35;
out B35::k;
shows Q«my $z35 = 200; class B35 { constant k = do { $z35 = 4; 5 } }; say $z35; say B35::k»,
    '200', '5';

my $z36 = 200;
class B36 { constant k = { $z36 } };
out $z36;
out B36::k();
shows Q«my $z36 = 200; class B36 { constant k = { $z36 } }; say $z36; say B36::k()»,
    '200', '200';

my $z37 = 200;
class B37 { if 1 { constant k = $z37.defined } };
out $z37;
shows Q«my $z37 = 200; class B37 { if 1 { constant k = $z37.defined } }; say $z37»,
    '200';

my $z38 = 200;
class B38 { method m { 1 }; constant k = $z38.defined };
out $z38;
shows Q«my $z38 = 200; class B38 { method m { 1 }; constant k = $z38.defined }; say $z38»,
    '200';

my $z39 = 200;
class B39 { my $k = BEGIN $z39.defined;
out $k };
out $z39;
shows Q«my $z39 = 200; class B39 { my $k = BEGIN $z39.defined; say $k }; say $z39»,
    'False', '200';

my $z40 = 200;
class B40 { { BEGIN $z40.defined; } };
out $z40;
shows Q«my $z40 = 200; class B40 { { BEGIN $z40.defined; } }; say $z40»,
    '200';

my $z41 = 200;
class B41 { { constant k = $z41.defined } };
out $z41;
shows Q«my $z41 = 200; class B41 { { constant k = $z41.defined } }; say $z41»,
    '200';

my $z42 = 200;
class B42 { { my $k = BEGIN $z42.defined;
out $k } };
out $z42;
shows Q«my $z42 = 200; class B42 { { my $k = BEGIN $z42.defined; say $k } }; say $z42»,
    'False', '200';

my $z43 = 200;
class B43 { { my $z43 = 2; constant k = $z43.defined;
out $z43 } };
out $z43;
shows Q«my $z43 = 200; class B43 { { my $z43 = 2; constant k = $z43.defined; say $z43 } }; say $z43»,
    '2', '200';

my $z44 = 200;
grammar A44 { token TOP { <?{ $z44 == 200 }> . } };
class B44 { BEGIN { $z44 } };
out so A44.parse("x");
shows Q«my $z44 = 200; grammar A44 { token TOP { <?{ $z44 == 200 }> . } }; class B44 { BEGIN { $z44 } }; say so A44.parse("x")»,
    'True';

my $z45 = 200;
module B45 { constant k = $z45.defined };
out $z45;
shows Q«my $z45 = 200; module B45 { constant k = $z45.defined }; say $z45»,
    '200';

my $z46 = 200; my $y46 = 1;
class A46 { method m { $z46++; $y46++ } };
class B46 { BEGIN { $z46; $y46 } };
out A46.m;
out $z46;
out $y46;
shows Q«my $z46 = 200; my $y46 = 1; class A46 { method m { $z46++; $y46++ } }; class B46 { BEGIN { $z46; $y46 } }; say A46.m; say $z46; say $y46»,
    '1', '201', '2';

my $z47 = 200; my $y47 = 3;
class A47 { method m { $z47 + $y47 } };
class B47 { BEGIN { $z47 } };
class C47 { BEGIN { $y47 } };
out A47.m; $y47 = 4;
out A47.m;
shows Q«my $z47 = 200; my $y47 = 3; class A47 { method m { $z47 + $y47 } }; class B47 { BEGIN { $z47 } }; class C47 { BEGIN { $y47 } }; say A47.m; $y47 = 4; say A47.m»,
    '203', '204';

my $z48 = 200;
role A48 { method m { $z48++ } };
class C48 does A48 {};
class B48 { BEGIN { $z48 } };
out C48.m;
out $z48;
shows Q«my $z48 = 200; role A48 { method m { $z48++ } }; class C48 does A48 {}; class B48 { BEGIN { $z48 } }; say C48.m; say $z48»,
    '200', '201';

my $z49 = 200;
role R49 { method m { $z49 } };
class A49 does R49 { };
class B49 { BEGIN { $z49 } };
out A49.m; $z49 = 3;
out A49.m;
shows Q«my $z49 = 200; role R49 { method m { $z49 } }; class A49 does R49 { }; class B49 { BEGIN { $z49 } }; say A49.m; $z49 = 3; say A49.m»,
    '200', '3';

my $z50 = 200;
out 1;
class B50 { out 2; constant k = $z50.defined;
out 3 };
out $z50;
shows Q«my $z50 = 200; say 1; class B50 { say 2; constant k = $z50.defined; say 3 }; say $z50»,
    '1', '2', '3', '200';

my $z51 is default(4) = 200;
class A51 { method m { $z51 }; method n { $z51 = Nil } };
class B51 { BEGIN { $z51 } };
out A51.m; A51.n;
out $z51;
shows Q«my $z51 is default(4) = 200; class A51 { method m { $z51 }; method n { $z51 = Nil } }; class B51 { BEGIN { $z51 } }; say A51.m; A51.n; say $z51»,
    '200', '4';

my $z52;
class A52 { method m { $z52 } };
class B52 { BEGIN { $z52 = 5 } };
out A52.m; $z52 = 6;
out A52.m;
shows Q«my $z52; class A52 { method m { $z52 } }; class B52 { BEGIN { $z52 = 5 } }; say A52.m; $z52 = 6; say A52.m»,
    '5', '6';

my $z53;
class A53 { method m { $z53++ } };
class B53 { BEGIN { $z53 = 7 } };
out A53.m;
out $z53;
shows Q«my $z53; class A53 { method m { $z53++ } }; class B53 { BEGIN { $z53 = 7 } }; say A53.m; say $z53»,
    '7', '8';

my %z54 = a => 1;
class A54 { method m { %z54<a> }; method w { %z54<b> = 2 } };
class B54 { BEGIN { %z54 } };
out A54.m; A54.w;
out %z54.sort;
shows Q«my %z54 = a => 1; class A54 { method m { %z54<a> }; method w { %z54<b> = 2 } }; class B54 { BEGIN { %z54 } }; say A54.m; A54.w; say %z54.sort»,
    '1', '(a => 1 b => 2)';

my %z55 = a=>1;
class A55 { method m { %z55<b> = 2; %z55.elems } };
class B55 { BEGIN { %z55 } };
out A55.m;
out %z55<b>;
shows Q«my %z55 = a=>1; class A55 { method m { %z55<b> = 2; %z55.elems } }; class B55 { BEGIN { %z55 } }; say A55.m; say %z55<b>»,
    '2', '2';

my &z = { 200 };
class A56 { method m { z() } };
class B56 { BEGIN { &z } };
out A56.m; &z = { 3 };
out A56.m;
shows Q«my &z = { 200 }; class A56 { method m { z() } }; class B56 { BEGIN { &z } }; say A56.m; &z = { 3 }; say A56.m»,
    '200', '3';

my @z57 = 1, 2;
class A57 { method m { @z57 } };
class B57 { BEGIN { @z57 } };
out A57.m; @z57.push: 3;
out A57.m; @z57 = 9, 8;
out A57.m;
shows Q«my @z57 = 1, 2; class A57 { method m { @z57 } }; class B57 { BEGIN { @z57 } }; say A57.m; @z57.push: 3; say A57.m; @z57 = 9, 8; say A57.m»,
    '[1 2]', '[1 2 3]', '[9 8]';

my @z58 = 1,2;
class A58 { method m { @z58.push(3) } };
class B58 { BEGIN { @z58 } }; A58.m;
out @z58;
shows Q«my @z58 = 1,2; class A58 { method m { @z58.push(3) } }; class B58 { BEGIN { @z58 } }; A58.m; say @z58»,
    '[1 2 3]';

my @z59 = 200;
class B59 { constant k = @z59.elems };
out @z59;
out B59::k;
shows Q«my @z59 = 200; class B59 { constant k = @z59.elems }; say @z59; say B59::k»,
    '[200]', '0';

my @z60;
class A60 { method m { @z60.push(3) } };
class B60 { BEGIN { @z60.push(1) } }; A60.m;
out @z60;
shows Q«my @z60; class A60 { method m { @z60.push(3) } }; class B60 { BEGIN { @z60.push(1) } }; A60.m; say @z60»,
    '[1 3]';

# A class's own variable stays its own when its routine binds it.
my $z61 = 3;
class C61 { our $z61 = 35; sub s { our sub g { $z61 := 44; out EVAL q[$z61] } }; s };
C61::g();
shows Q«my $z = 3; class C { our $z = 35; sub s { our sub g { $z := 44; say EVAL q[$z] } }; s }; C::g()»,
    '44';

# A method in a nested block: the class takes another way through the compiler
# (#26028).

my $z71 = 200;
class B71 { constant k = $z71.defined; { method y { 1 } } };
out $z71;
out B71.y;
shows Q«my $z = 200; class B { constant k = $z.defined; { method y { 1 } } }; say $z; say B.y»,
    '200', '1';

my $z72 = 200;
class A72 { method m { $z72++ } };
class B72 { constant k = $z72.defined; { method y { $z72 } }; BEGIN { $z72 } };
out A72.m;
out $z72;
out B72.y;
shows Q«my $z = 200; class A { method m { $z++ } }; class B { constant k = $z.defined; { method y { $z } }; BEGIN { $z } }; say A.m; say $z; say B.y»,
    '200', '201', '201';

my &c70; my $z73 = 200;
class B73 { BEGIN { &c70 = { $z73++ } }; { method y { c70() } } };
out B73.y;
out $z73;
shows Q«my &c; my $z = 200; class B { BEGIN { &c = { $z++ } }; { method y { c() } } }; say B.y; say $z»,
    '200', '201';

my $z74 = 200;
class B74 { has $.a = BEGIN $z74.defined; { method y { $z74++ } }; BEGIN { $z74 } };
out $z74;
out B74.y;
out $z74;
out B74.new.a;
shows Q«my $z = 200; class B { has $.a = BEGIN $z.defined; { method y { $z++ } }; BEGIN { $z } }; say $z; say B.y; say $z; say B.new.a»,
    '200', '200', '201', 'False';

my &c71; my $z75 = 200;
class B75 { { BEGIN { &c71 = { $z75++ } }; method y { c71() } } };
out B75.y;
out $z75;
shows Q«my &c; my $z = 200; class B { { BEGIN { &c = { $z++ } }; method y { c() } } }; say B.y; say $z»,
    '200', '201';

my @z76 = 3;
class B76 { { BEGIN { @z76.push(4) }; method y { @z76 } } };
out B76.y;
out @z76;
shows Q«my @z = 3; class B { { BEGIN { @z.push(4) }; method y { @z } } }; say B.y; say @z»,
    '[3]', '[3]';

my $z77 = 200;
class B77 { { my $y77 = 4; constant k = $z77.defined; method y { k, $y77 } } };
out B77.y;
out $z77;
shows Q«my $z = 200; class B { { my $y = 4; constant k = $z.defined; method y { k, $y } } }; say B.y; say $z»,
    '(False 4)', '200';

my \t70 = 5; my $z78 = 2;
class B78 { constant k = $z78.defined; { method y { t70 + $z78 } } };
out B78.y;
shows Q«my \t = 5; my $z = 2; class B { constant k = $z.defined; { method y { t + $z } } }; say B.y»,
    '7';

# A cell that holds the variable's own cell is not followed twice at once: each
# of these stopped for good.

my Int $z81 = 200;
class A81 { BEGIN { $z81 }; method m { (1, 2).grep({ $z81.chars }).join } };
my $c81 = { $z81.chars };
out $c81();
out A81.m;
shows Q«my Int $z = 200; class A { BEGIN { $z }; method m { (1, 2).grep({ $z.chars }).join } }; my $c = { $z.chars }; say $c(); say A.m»,
    '3', '12';

my Str $z82 = "ab";
class A82 { constant K = $z82.defined; method m { (1, 2).map({ $z82.chars }).join } };
my $c82 = { $z82.chars };
out $c82();
out A82.m;
shows Q«my Str $z = "ab"; class A { constant K = $z.defined; method m { (1, 2).map({ $z.chars }).join } }; my $c = { $z.chars }; say $c(); say A.m»,
    '2', '22';

my Int $z83 = 200;
class A83 { method m { (1, 2).map({ $z83.chars }).join } };
class B83 { BEGIN { $z83 } };
my $c83 = { $z83.chars };
out $c83();
out A83.m;
shows Q«my Int $z = 200; class A { method m { (1, 2).map({ $z.chars }).join } }; class B { BEGIN { $z } }; my $c = { $z.chars }; say $c(); say A.m»,
    '3', '33';

my Int $z84 = 200;
BEGIN { $z84 };
class A84 { method m { (1, 2).map({ $z84.chars }).join } };
my $c84 = { $z84.chars };
out $c84();
out A84.m;
shows Q«my Int $z = 200; BEGIN { $z }; class A { method m { (1, 2).map({ $z.chars }).join } }; my $c = { $z.chars }; say $c(); say A.m»,
    '3', '33';

my Int $z85 = 200;
class A85 { has $.q = BEGIN $z85.defined; method m { (1, 2).map({ $z85.chars }).join } };
my $c85 = { $z85.chars };
out $c85();
out A85.m;
shows Q«my Int $z = 200; class A { has $.q = BEGIN $z.defined; method m { (1, 2).map({ $z.chars }).join } }; my $c = { $z.chars }; say $c(); say A.m»,
    '3', '33';
