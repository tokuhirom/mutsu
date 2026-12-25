use Test;

# What a closure hands back is the variable's container, not a copy
# (#24112, #24129, #24130).
plan 63;

# The value of `c`, or the name of the exception it throws.
sub e(&c) { my $r = try c(); $! ?? $!.^name !! $r }

is (e({ my @o; sub ro($k) { my $b = -> { $k }; $b }; my &g = ro(1); my $q := g(); $q = 9; @o.push: ($q).gist;; @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; sub cp($k is copy) { my $b = -> { $k }; $b }; my &h = cp(1); my $q := h(); $q = 9; @o.push: (h()).gist;; @o.join("|") })).raku,
    Q｢"9"｣;
is (e({ my @o; sub cp($k is copy) { my $b = { $k }; $b }; my &h = cp(1); my $q := h(); $q = 9; @o.push: (h()).gist;; @o.join("|") })).raku,
    Q｢"9"｣;
is (e({ my @o; sub cp($k is copy) { return { $k } }; my &h = cp(1); h() = 9; @o.push: (h()).gist;; @o.join("|") })).raku,
    Q｢"9"｣;
is (e({ my @o; sub cp($k is copy) { my &b = -> { $k }; my &c = -> $n { $k = $n }; (&b, &c) }; my (&b, &c) := cp(1); c(5); @o.push: (b()).gist; my $q := b(); $q = 7; c(8); @o.push: (b(), $q).gist;; @o.join("|") })).raku,
    Q｢"5|(8 8)"｣;
is (e({ my @o; my @s; for 1..3 -> $k is copy { @s.push: { $k } }; my $q := @s[1](); $q = 9; @o.push: (@s.map({ $_() }).join(",")).gist; @o.join("|") })).raku,
    Q｢"1,9,3"｣;
is (e({ my @o; my @s; for 1..3 -> $k { @s.push: { $k } }; my $q := @s[1](); $q = 9; @o.push: ($q).gist;; @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; my @a = 1,2,3; my @s; for @a -> $k is rw { @s.push: { $k } }; my $q := @s[1](); $q = 9; @o.push: (@a).gist;; @o.join("|") })).raku,
    Q｢"[1 9 3]"｣;
is (e({ my @o; class RowRC9 { method m($k is copy) { -> { $k } } }; my &h = RowRC9.m(1); my $q := h(); $q = 9; @o.push: (h()).gist;; @o.join("|") })).raku,
    Q｢"9"｣;
is (e({ my @o; sub mk(Int $k is copy) { -> { $k } }; my &h = mk(1); my $q := h(); $q = 'x'; @o.push: (h()).gist;; @o.join("|") })).raku,
    Q｢"X::TypeCheck::Assignment"｣;
is (e({ my @o; sub mk($k is copy) { -> { $k++ } }; my &h = mk(1); h(); h(); @o.push: (h()).gist;; @o.join("|") })).raku,
    Q｢"3"｣;
is (e({ my @o; sub mk($k is copy) { my $b = -> { $k }; $k = 5; $b }; my &h = mk(1); @o.push: (h()).gist; my $q := h(); $q = 6; @o.push: (h()).gist;; @o.join("|") })).raku,
    Q｢"5|6"｣;
is (e({ my @o; sub mk(:$k is copy) { -> { $k } }; my &h = mk(:k(1)); my $q := h(); $q = 9; @o.push: (h()).gist;; @o.join("|") })).raku,
    Q｢"9"｣;
is (e({ my @o; sub mk($k is copy = 3) { -> { $k } }; my &h = mk(); my $q := h(); $q = 9; @o.push: (h()).gist;; @o.join("|") })).raku,
    Q｢"9"｣;
is (e({ my @o; sub ro($k) { -> { $k } }; my &g = ro(1); g()++; @o.push: (g()).gist;; @o.join("|") })).raku,
    Q｢"X::Multi::NoMatch"｣;
is (e({ my @o; sub ro($k) { -> { -> { $k } } }; my &g = ro(1)(); my $q := g(); $q = 9; @o.push: ($q).gist;; @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; sub cp($k is copy) { -> { -> { $k } } }; my &f = cp(1); my $q := f()(); $q = 9; @o.push: (f()()).gist;; @o.join("|") })).raku,
    Q｢"9"｣;
is (e({ my @o; sub ro($k) { -> { $k } }; my $v = 1; my &g = ro($v); $v = 2; @o.push: (g()).gist; my @a = g(), 3; @a[0] = 7; @o.push: (@a, g()).gist;; @o.join("|") })).raku,
    Q｢"1|([7 3] 1)"｣;
is (e({ my @o; sub cp($k is copy) { my sub b { $k }; &b }; my &h = cp(1); h(); @o.push: (h()).gist;; @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; sub cp($k is copy) { my sub b is rw { $k }; &b }; my &h = cp(1); h() = 5; @o.push: (h()).gist;; @o.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @o; my @s; for 1..3 -> $k is copy { @s.push: { $k }; $k += 10 }; my $q := @s[1](); $q = 9; @o.push: (@s.map({ $_() }).join(",")).gist; @o.join("|") })).raku,
    Q｢"11,9,13"｣;
is (e({ my @o; my @s; for 1..3 -> $k is copy { @s.push: { $k } }; for 7..8 -> $k is copy { @s.push: { $k } }; my $q := @s[3](); $q = 9; @o.push: (@s.map({ $_() }).join(",")).gist; @o.join("|") })).raku,
    Q｢"1,2,3,9,8"｣;
is (e({ my @o; my @s; my $k = 5; for 1..3 -> $k is copy { @s.push: { $k } }; @s.push: { $k }; $k = 6; @o.push: (@s.map({ $_() }).join(",")).gist; @o.join("|") })).raku,
    Q｢"1,2,3,6"｣;
is (e({ my @o; my @a = 1,2,3; my @s; for @a -> $k is copy { @s.push: { $k } }; @s[0]() = 7; @o.push: (@a, @s.map({ $_() }).join(",")).gist; @o.join("|") })).raku,
    Q｢"([1 2 3] 7,2,3)"｣;
is (e({ my @o; my @a = 1,2,3; my @s; for @a -> $k is rw { @s.push: { $k } }; @s[0]() = 7; @o.push: (@a).gist;; @o.join("|") })).raku,
    Q｢"[7 2 3]"｣;
is (e({ my @o; my @s; for 1..4 -> $a, $b is copy { @s.push: { $b } }; my $q := @s[0](); $q = 9; @o.push: (@s.map({ $_() }).join(",")).gist; @o.join("|") })).raku,
    Q｢"9,4"｣;
is (e({ my @o; my @s; for 1..4 -> $a, $b { @s.push: { $b } }; my $q := @s[0](); $q = 9; @o.push: (@s.map({ $_() }).join(",")).gist; @o.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @o; my @s = (1..3).map(-> $k is copy { { $k } }); my $q := @s[0]; @o.push: ($q.^name).gist;; @o.join("|") })).raku,
    Q｢"Int"｣;
is (e({ my @o; my @s = (1..3).map(-> $k is copy { my $b = { $k }; $b }); my $q := @s[0](); $q = 9; @o.push: (@s.map({ $_() }).join(",")).gist; @o.join("|") })).raku,
    Q｢"9,2,3"｣;
is (e({ my @o; my @s; given 5 -> $k is copy { @s.push: { $k } }; my $q := @s[0](); $q = 9; @o.push: (@s[0]()).gist;; @o.join("|") })).raku,
    Q｢"9"｣;
is (e({ my @o; my @s; if 5 -> $k is copy { @s.push: { $k } }; my $q := @s[0](); $q = 9; @o.push: (@s[0]()).gist;; @o.join("|") })).raku,
    Q｢"9"｣;
is (e({ my @o; sub f(Array $k is copy) { { $k } }; my $a = [1,2]; my &h = f($a); my $q := h(); $q = [3]; @o.push: ($a, h()).gist;; @o.join("|") })).raku,
    Q｢"X::TypeCheck::Assignment"｣;
is (e({ my @o; sub f(&k is copy) { { &k } }; my &h = f({ 5 }); @o.push: (h()()).gist;; @o.join("|") })).raku,
    Q｢"X::Method::NotFound"｣;
is (e({ my @o; sub f($k is copy) { my &g = { $k }; g() = 5; $k }; @o.push: (f(1)).gist;; @o.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @o; sub f($k is copy) { my &g = { $k }; my $r := g(); $k = 8; $r }; @o.push: (f(1)).gist;; @o.join("|") })).raku,
    Q｢"8"｣;
is (e({ my @o; sub f($k is copy) { start { $k } }; @o.push: (await f(3)).gist;; @o.join("|") })).raku,
    Q｢"3"｣;
is (e({ my @o; sub f($k is copy) { lazy gather { take $k; take $k } }; @o.push: (f(3).list).gist;; @o.join("|") })).raku,
    Q｢"(...)"｣;
is (e({ my @o; sub f($k is copy where * > 0) { { $k } }; my &h = f(3); h() = -1; @o.push: (h()).gist;; @o.join("|") })).raku,
    Q｢"X::TypeCheck::Assignment"｣;
is (e({ my @o; sub f(int $k is copy) { { $k } }; my &h = f(3); @o.push: (h() + 1).gist;; @o.join("|") })).raku,
    Q｢"X::TypeCheck::Assignment"｣;
is (e({ my @o; sub f($k is copy, $n = 0) { return { $k } if $n == 3; my &r = f($k + 1, $n + 1); my &m = { $k }; (r() , m()) .sum; { $k + $n } }; @o.push: (f(1)()).gist;; @o.join("|") })).raku,
    Q｢"X::TypeCheck::Assignment"｣;
is (e({ my @o; class C { has $.v is rw }; sub f(C $k is copy) { { $k } }; my $c = C.new(v => 1); f($c)().v = 5; @o.push: ($c.v).gist; my &h = f($c); h() = C.new(v => 9); @o.push: ($c.v, h().v).gist;; @o.join("|") })).raku,
    Q｢"X::Method::NotFound"｣;
is (e({ my @o; sub f($k is copy) { sub g { $k }; my &h = { $k }; h() = 4; g() }; @o.push: (f(1)).gist;; @o.join("|") })).raku,
    Q｢"4"｣;
is (e({ my @o; sub f(($a is copy, $b)) { { $a } }; my &h = f((1,2)); h() = 4; @o.push: (h()).gist;; @o.join("|") })).raku,
    Q｢"X::TypeCheck::Assignment"｣;
is (e({ my @o; sub f($k is copy) { class { method m is rw { $k } } }; my \c = f(1); c.m = 3; @o.push: (c.m).gist;; @o.join("|") })).raku,
    Q｢"3"｣;
is (e({ my @o; my @s; given 5 { my $k = $_; @s.push: { $k } }; @s[0]() = 9; @o.push: (@s[0]()).gist;; @o.join("|") })).raku,
    Q｢"9"｣;
is (e({ my @o; my @s; given 5 -> $k is copy { @s.push: { $k }; @s[0]() = 9; @o.push: ($k).gist; }; @o.push: (@s[0]()).gist;; @o.join("|") })).raku,
    Q｢"9|9"｣;
is (e({ my @o; my &s; given 5 -> $k is copy { &s = { $k }; }; s() = 9; @o.push: (s()).gist;; @o.join("|") })).raku,
    Q｢"9"｣;
is (e({ my @o; my @s; for 1..4 -> $a, $b is copy { my $c = $b; @s.push: { $c } }; @s[0]() = 9; @o.push: (@s.map({ $_() }).join(",")).gist; @o.join("|") })).raku,
    Q｢"9,4"｣;
is (e({ my @o; my @s; for 1..4 -> $a, $b is copy { @s.push: { $b }; @s[*-1]() = 9; @o.push: ($b).gist; }; @o.join("|") })).raku,
    Q｢"9|9"｣;
is (e({ my @o; my @s; for (1,2),(3,4) -> ($a, $b is copy) { @s.push: { $b } }; @s[0]() = 9; @o.push: (@s.map({ $_() }).join(",")).gist; @o.join("|") })).raku,
    Q｢"9,4"｣;
is (e({ my @o; my @s; for ^3 { my $k = $_; @s.push: { $k } }; @s[0]() = 9; @o.push: (@s.map({ $_() }).join(",")).gist; @o.join("|") })).raku,
    Q｢"9,1,2"｣;
is (e({ my @o; my @s; my $i = 0; while $i < 3 { my $k = $i; @s.push: { $k }; $i++ }; @s[1]() = 9; @o.push: (@s.map({ $_() }).join(",")).gist; @o.join("|") })).raku,
    Q｢"0,9,2"｣;
is (e({ my @o; my @s; my $i = 0; while $i < 3 { my $k := $i; @s.push: { $k }; $i++ }; @o.push: (@s.map({ $_() }).join(",")).gist; @o.join("|") })).raku,
    Q｢"3,3,3"｣;
is (e({ my @o; my @a = 1,2,3; my @s; for ^3 { my $k := @a[$_]; @s.push: { $k } }; @s[1]() = 9; @o.push: (@a).gist;; @o.join("|") })).raku,
    Q｢"[1 9 3]"｣;
is (e({ my @o; my @s; for ^3 { my $k; $k = $_; @s.push: { $k } }; @s[1]() = 9; @o.push: (@s.map({ $_() }).join(",")).gist; @o.join("|") })).raku,
    Q｢"0,9,2"｣;
is (e({ my @o; my @s; for ^3 { my $k = $_; @s.push: { $k }; $k += 10 }; @s[1]() = 9; @o.push: (@s.map({ $_() }).join(",")).gist; @o.join("|") })).raku,
    Q｢"10,9,12"｣;
is (e({ my @o; my @s; for ^3 { my @k = $_; @s.push: { @k } }; @s[1]() = 9,8; @o.push: (@s.map({ $_().join("-") }).join(",")).gist; @o.join("|") })).raku,
    Q｢"0,9-8,2"｣;
is (e({ my @o; my @s; for ^3 -> $n { my $k = [$n]; @s.push: { $k } }; @s[1]() = 9; @o.push: (@s.map({ $_().gist }).join(",")).gist; @o.join("|") })).raku,
    Q｢"[0],9,[2]"｣;
is (e({ my @o; my @s; loop (my $i = 0; $i < 3; $i++) { my $k = $i; @s.push: { $k } }; @s[1]() = 9; @o.push: (@s.map({ $_() }).join(",")).gist; @o.join("|") })).raku,
    Q｢"0,9,2"｣;
is (e({ my @o; my @s; for ^3 { my $k = $_; for ^2 { my $j = $_; @s.push: { $j + $k }; @s.push: { $j }; @s.push: { $k } } }; @s[2]() = 9; @s[1]() = 7; @o.push: (@s.map({ $_() }).join(",")).gist; @o.join("|") })).raku,
    Q｢"16,7,9,10,1,9,1,0,1,2,1,1,2,0,2,3,1,2"｣;
is (e({ my @o; my @s; for 1..6 -> $a, $b is copy, $c is copy { @s.push: { $b }; @s.push: { $c } }; @s[0]() = 9; @s[3]() = 8; @o.push: (@s.map({ $_() }).join(",")).gist; @o.join("|") })).raku,
    Q｢"9,3,5,8"｣;
is (e({ my @o; my @p; for ^3 { my $k = $_; @p.push: start { $k } }; @o.push: ((await @p).join(",")).gist;; @o.join("|") })).raku,
    Q｢"0,1,2"｣;
is (e({ my @o; my @s; for ^3 { my Int $k = $_; @s.push: { $k } }; @s[1]() = "x"; @o.push: (@s.map({ $_() }).join(",")).gist; @o.join("|") })).raku,
    Q｢"X::TypeCheck::Assignment"｣;
