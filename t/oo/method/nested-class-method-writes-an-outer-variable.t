use Test;

# A method of a class nested in a class, and the default of an attribute, write and
# bind the variables around both (#26046).

plan 25;

my @out;
sub out(|c) { @out.push: c.list.map(*.gist).join }

@out = ();
{ my $n = 0; my $b := $n; class C0 { class D { method k(\x) { $b := x } } }; my $q = 7; C0::D.k($q); $b++; out "$b $q $n" }
is @out.join('|'), '8 8 0', 'my $n = 0; my $b := $n; class C0 { class D { method k(x) { $b := x } }';

@out = ();
{ my $n = 0; my $b := $n; sub g(\x) { $b := x }; class C1 { class D { method k(\x) { $b := x } } }; my $q = 7; C1::D.k($q); $b++; out "$b $q $n" }
is @out.join('|'), '8 8 0', 'my $n = 0; my $b := $n; sub g(x) { $b := x }; class C1 { class D { met';

@out = ();
{ my $n = 0; my $b = 1; class C2 { class D { method k(\x) { $b := x } } }; my $q = 7; C2::D.k($q); $b++; out "$b $q $n" }
is @out.join('|'), '8 8 0', 'my $n = 0; my $b = 1; class C2 { class D { method k(x) { $b := x } } }';

@out = ();
{ my $n = 0; my $b = 1; class C3 { class D { method k(\x) { $b = x } } }; my $q = 7; C3::D.k($q); $b++; out "$b $q $n" }
is @out.join('|'), '8 7 0', 'my $n = 0; my $b = 1; class C3 { class D { method k(x) { $b = x } } };';

@out = ();
{ my $n = 0; my $b := $n; class C4 { class D { method k(\x) { $b = x } } }; my $q = 7; C4::D.k($q); $b++; out "$b $q $n" }
is @out.join('|'), '8 7 8', 'my $n = 0; my $b := $n; class C4 { class D { method k(x) { $b = x } } ';

@out = ();
sub f { my $n = 0; my $b := $n; my class C5 { my class D { method k(\x) { $b := x } }; method d { D } }; my $q = 7; C5.d.k($q); $b++; out "$b $q $n" }; f;
is @out.join('|'), '8 8 0', 'sub f { my $n = 0; my $b := $n; my class C5 { my class D { method k(x)';

@out = ();
{ my $n = 0; my $b := $n; class C6 { sub k(\x) { $b := x }; method d(\x) { k(x) } }; my $q = 7; C6.d($q); $b++; out "$b $q $n" }
is @out.join('|'), '8 8 0', 'my $n = 0; my $b := $n; class C6 { sub k(x) { $b := x }; method d(x) {';

@out = ();
{ my $n = 0; my $b := $n; module M7 { class C7 { method d(\x) { $b := x } } }; my $q = 7; M7::C7.d($q); $b++; out "$b $q $n" }
is @out.join('|'), '8 8 0', 'my $n = 0; my $b := $n; module M7 { class C7 { method d(x) { $b := x }';

@out = ();
{ my $n = 0; my $b := $n; module M8 { our sub d(\x) { $b := x } }; my $q = 7; M8::d($q); $b++; out "$b $q $n" }
is @out.join('|'), '8 8 0', 'my $n = 0; my $b := $n; module M8 { our sub d(x) { $b := x } }; my $q ';

@out = ();
{ my $n = 0; my $b := $n; role R9 { my class D { method k(\x) { $b := x } }; method d { D } }; class C9 does R9 {}; my $q = 7; C9.d.k($q); $b++; out "$b $q $n" }
is @out.join('|'), '8 8 0', 'my $n = 0; my $b := $n; role R9 { my class D { method k(x) { $b := x }';

@out = ();
{ my @b = 1,2; class C10 { class D { method k(\x) { @b := x } } }; my @q = 7; C10::D.k(@q); @b.push(1); out @b, @q }
is @out.join('|'), '[7 1][7 1]', 'my @b = 1,2; class C10 { class D { method k(x) { @b := x } } }; my @q ';

@out = ();
{ my $b = 1; class C11 { class D { class E { method k(\x) { $b = x } } } }; C11::D::E.k(5); out $b }
is @out.join('|'), '5', 'my $b = 1; class C11 { class D { class E { method k(x) { $b = x } } } ';

@out = ();
{ my $b = 1; class C12 { class D { has $.z = $b++ } }; C12::D.new; out $b }
is @out.join('|'), '2', 'my $b = 1; class C12 { class D { has $.z = $b++ } }; C12::D.new; say $';

@out = ();
{ my $b = 1; class C13 { class D { has $.z = ($b := 4) } }; C13::D.new; out $b }
is @out.join('|'), '4', 'my $b = 1; class C13 { class D { has $.z = ($b := 4) } }; C13::D.new; ';

@out = ();
{ my $b = 1; class C14 { my $b = 2; class D { method k(\x) { $b = x }; method r { $b } } }; C14::D.k(5); out $b, C14::D.r }
is @out.join('|'), '15', 'my $b = 1; class C14 { my $b = 2; class D { method k(x) { $b = x }; me';

@out = ();
for 1,2 { my $b = $_; my class C15 { class D { method k(\x) { $b += x } } }; C15::D.k(5); out $b }
is @out.join('|'), '6|7', 'for 1,2 { my $b = $_; my class C15 { class D { method k(x) { $b += x }';

@out = ();
{ my $b = 1; class C16 { method m { class D { method k(\x) { $b = x } }; D.k(9) } }; C16.m; out $b }
is @out.join('|'), '9', 'my $b = 1; class C16 { method m { class D { method k(x) { $b = x } }; ';

@out = ();
{ my $b = 1; class C17 { class D { method k(\x) { $b = x } } }; C17::D.k(5); out $b }
is @out.join('|'), '5', 'my $b = 1; class C17 { class D { method k(x) { $b = x } } }; C17::D.k(';

@out = ();
{ my $b = 1; class C18 { class D { method k(\x) { $b = x; $b } } }; out C18::D.k(5); out $b }
is @out.join('|'), '5|5', 'my $b = 1; class C18 { class D { method k(x) { $b = x; $b } } }; say C';

@out = ();
{ my $b = 1; class C19 { method z { $b = 3 }; class D { method k(\x) { $b = x } } }; C19::D.k(5); out $b }
is @out.join('|'), '5', 'my $b = 1; class C19 { method z { $b = 3 }; class D { method k(x) { $b';

@out = ();
{ my $b = 1; class C20 { class D { method k { $b = 5 } } }; C20::D.k; out $b }
is @out.join('|'), '5', 'my $b = 1; class C20 { class D { method k { $b = 5 } } }; C20::D.k; sa';

@out = ();
{ my $b = 1; class C21 { class D { method k { $b++ } } }; C21::D.k; out $b }
is @out.join('|'), '2', 'my $b = 1; class C21 { class D { method k { $b++ } } }; C21::D.k; say ';

@out = ();
{ my $b = 1; class C22 { class D { method k { $b++ }; method r { $b } } }; C22::D.k; $b += 10; out C22::D.r }
is @out.join('|'), '12', 'my $b = 1; class C22 { class D { method k { $b++ }; method r { $b } } ';

@out = ();
{ my $n = 0; my $b = 1; class C23 { has $.a = do { $b := 5; 1 } }; C23.new; out $b; out $n }
is @out.join('|'), '5|0', 'my $n = 0; my $b = 1; class C23 { has $.a = do { $b := 5; 1 } }; C23.n';

@out = ();
{ my $n = 0; my $b := $n; class C24 { has $.a = ($b := 5) }; C24.new; out $b; out $n }
is @out.join('|'), '5|0', 'my $n = 0; my $b := $n; class C24 { has $.a = ($b := 5) }; C24.new; sa';
