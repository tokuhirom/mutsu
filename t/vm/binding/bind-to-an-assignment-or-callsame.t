use Test;

# Binding to `callsame` or to an assignment takes the container it hands over
# (#24179).

plan 48;

# The value of `c`, or the name of the exception it throws.
sub e(&c) { my $r = try c(); $! ?? $!.^name !! $r }

is (e({ my @o; class W { has $.a is rw = 16 }; W.^find_method('a').wrap(sub ($obj, |args) is rw { my \c := callsame; c }); my $w = W.new(a => 1); $w.a = 5; @o.push(($w.a).gist); @o.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @o; class W2 { has $.a is rw = 16 }; W2.^find_method('a').wrap(sub ($obj, |args) is rw { my $c := callsame; $c }); my $w = W2.new(a => 1); $w.a = 5; @o.push(($w.a).gist); @o.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @o; class W3 { has $.a is rw = 16 }; W3.^find_method('a').wrap(sub ($obj, |args) is rw { my \c = callsame; c }); my $w = W3.new(a => 1); $w.a = 5; @o.push(($w.a).gist); @o.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @o; class W4 { has $.a is rw = 16 }; W4.^find_method('a').wrap(sub ($obj, |args) is rw { my \c := callwith($obj); c }); my $w = W4.new(a => 1); $w.a = 5; @o.push(($w.a).gist); @o.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @o; class P { has $.a is rw = 1; method m is rw { $!a } }; class R is P { method m is rw { my \c := callsame; c } }; my $q = R.new; $q.m = 7; @o.push(($q.a).gist); @o.join("|") })).raku,
    Q｢"7"｣;
is (e({ my @o; class P2 { has $.a is rw = 1; method m is rw { $!a } }; class Q2 is P2 { method m is rw { my \c := callsame; c = 9; c } }; my $q = Q2.new; $q.m; @o.push(($q.a).gist); @o.join("|") })).raku,
    Q｢"9"｣;
is (e({ my @o; class P3 { has $.a is rw = 1; method m is rw { $!a } }; class Q3 is P3 { method m is rw { my \c := nextcallee()(self); c } }; my $q = Q3.new; $q.m = 7; @o.push(($q.a).gist); @o.join("|") })).raku,
    Q｢"7"｣;
is (e({ my @o; my $v = 1; sub f() is rw { $v }; &f.wrap(sub () is rw { my \c := callsame; c }); f() = 4; @o.push(($v).gist); @o.join("|") })).raku,
    Q｢"4"｣;
is (e({ my @o; my $v = 1; multi f(Int $x) is rw { my \c := callsame; c }; multi f($x) is rw { $v }; f(3) = 4; @o.push(($v).gist); @o.join("|") })).raku,
    Q｢"4"｣;
is (e({ my @o; my \t = $ = 7; t += 4; @o.push((t).gist); @o.join("|") })).raku,
    Q｢"11"｣;
is (e({ my @o; my \t = $ = 7; t = 4; @o.push((t).gist); @o.join("|") })).raku,
    Q｢"4"｣;
is (e({ my @o; my \t := $ = 7; t++; @o.push((t).gist); @o.join("|") })).raku,
    Q｢"8"｣;
is (e({ my @o; my \t = my $x = 7; t++; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"8"｣;
is (e({ my @o; my $x = 1; my \t = $x; t++; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"2"｣;
is (e({ my @o; my $x = 1; my \t = $x = 3; t++; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"4"｣;
is (e({ my @o; my @a; my \t = @a[0] = 3; t++; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[4]"｣;
is (e({ my @o; my \t = (state $ = 7); t += 4; @o.push((t).gist); @o.join("|") })).raku,
    Q｢"11"｣;
is (e({ my @o; my $x = 1; sub f is rw { $x }; my \k := f; k = 3; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"3"｣;
is (e({ my @o; my $x = 1; sub f is rw { $x }; my \k = f; k = 3; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"3"｣;
is (e({ my @o; my $x = 1; sub f is rw { $x }; my $k := f; $k = 3; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"3"｣;
is (e({ my @o; my $x = 1; my \k = ($x = 4); k = 3; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"3"｣;
is (e({ my @o; my $x = 1; my $k := ($x = 4); $k = 3; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"3"｣;
is (e({ my @o; my $k := ($ = 4); $k = 3; @o.push(($k).gist); @o.join("|") })).raku,
    Q｢"3"｣;
is (e({ my @o; my $k := $ = 4; $k = 3; @o.push(($k).gist); @o.join("|") })).raku,
    Q｢"3"｣;
is (e({ my @o; my @a; my $k := @a[1] = 4; $k = 3; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[(Any) 3]"｣;
is (e({ my @o; my \k = (my @b = 1,2); k.push(3); @o.push((@b).gist); @o.join("|") })).raku,
    Q｢"[1 2 3]"｣;
is (e({ my @o; my \k = my @b = 1,2; k.push(3); @o.push((@b).gist); k = 5; @o.push((@b).gist); @o.join("|") })).raku,
    Q｢"[1 2 3]|[5]"｣;
is (e({ my @o; my \k = my %b = a => 1; k<b> = 3; @o.push((%b.elems).gist); @o.join("|") })).raku,
    Q｢"2"｣;
is (e({ my @o; my \k = state $z = 7; k++; @o.push(($z).gist); @o.join("|") })).raku,
    Q｢"8"｣;
is (e({ my @o; my \k = our $zz = 7; k++; @o.push(($zz).gist); @o.join("|") })).raku,
    Q｢"8"｣;
is (e({ my @o; my $x = 1; my \k = $x += 4; k++; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"6"｣;
is (e({ my @o; my $x = 1; my \k = ++$x; k++; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"X::Multi::NoMatch"｣;
is (e({ my @o; my $x; my \k = $x //= 4; k++; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @o; my %h; my \k = %h<a> = 4; k++; @o.push((%h).gist); @o.join("|") })).raku,
    Q｢"\{a => 5}"｣;
is (e({ my @o; class A35 { has $.x is rw }; my $o = A35.new; my \k = $o.x = 4; k++; @o.push(($o.x).gist); @o.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @o; my \k = 4 + ($ = 3); k++; @o.push((k).gist); @o.join("|") })).raku,
    Q｢"X::Multi::NoMatch"｣;
is (e({ my @o; my ($x, $y); my \k = $x = $y = 3; k++; @o.push(($x, $y).gist); @o.join("|") })).raku,
    Q｢"(4 3)"｣;
is (e({ my @o; my $x; my \k = do { $x = 3 }; k++; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"4"｣;
is (e({ my @o; my $x = 2; my \k = $x .= succ; k++; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"4"｣;
is (e({ my @o; my \k := my $x = 7; k++; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"8"｣;
is (e({ my @o; my \k = my Int $x = 7; k = 'a'; @o.join("|") })).raku,
    Q｢"X::TypeCheck::Assignment"｣;
is (e({ my @o; my $x; my \k = ($x = 3) if 1; k++; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"4"｣;
is (e({ my @o; my $v = 1; multi f(Int $x) is rw { callsame }; multi f($x) is rw { $v }; f(3) = 4; @o.push(($v).gist); @o.join("|") })).raku,
    Q｢"4"｣;
is (e({ my @o; my $v = 1; multi f(Int $x) is rw { nextsame }; multi f($x) is rw { $v }; f(3) = 4; @o.push(($v).gist); @o.join("|") })).raku,
    Q｢"4"｣;
is (e({ my @o; my $v = 1; multi f(Int $x) is rw { my $c := callsame; $c }; multi f($x) is rw { $v }; f(3) = 4; @o.push(($v).gist); @o.join("|") })).raku,
    Q｢"4"｣;
is (e({ my @o; my $v = 1; multi f(Int $x) is rw { my $c := callsame; $c }; multi f($x) is rw { $v }; f(3)++; @o.push(($v).gist); @o.join("|") })).raku,
    Q｢"2"｣;
is (e({ my @o; my $v = 1; multi f(Int $x) is rw { callsame }; multi f($x) is rw { $v }; f(3) += 4; @o.push(($v).gist); @o.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @o; my $v = 1; class C { multi method f(Int $x) is rw { callsame }; multi method f($x) is rw { $v } }; C.f(3) = 4; @o.push(($v).gist); @o.join("|") })).raku,
    Q｢"4"｣;
