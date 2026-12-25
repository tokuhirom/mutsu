use Test;

# The last statement of a block that a bind, a call or an assignment reads
# answers its container: `my $y := do { $z = 4 }`, `f(try { $z })`,
# `(do { $z }) = 9`, `{ if 1 { $z = 4 } }() = 7`. #23989
plan 118;

is (do { my @o; my $z = 1; my $y := do { $z = 4 }; $y = 9; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"9"｣;
is (do { my @o; my $z = 1; my $y := do if 1 { $z = 4 }; $y = 9; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"9"｣;
is (do { my @o; my $z = 1; my $y := (try { $z = 4 }); $y = 9; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"9"｣;
is (do { my @o; class RowXdotail4 { has $.x is rw }; my $a = RowXdotail4.new; my &f = { $a.x = 4 }; f() = 7; @o.push: ($a.x).gist; @o.join("|") }).raku,
    Q｢"7"｣;
is (do { my @o; class RowXdotail5 { has $!x; method m($v) is raw { $!x = $v }; method g { $!x } }; my $a = RowXdotail5.new; $a.m(3) = 8; @o.push: ($a.g).gist; @o.join("|") }).raku,
    Q｢"8"｣;
is (do { my @o; my &f = { my $q = 3 }; @o.push: ((f() = 7)).gist; @o.join("|") }).raku,
    Q｢"7"｣;
is (do { my @o; my @a; my &f = { @a[0;1] //= 3 }; f() = 7; @o.push: (@a).gist; @o.join("|") }).raku,
    Q｢"[[(Any) 7]]"｣;
is (do { my @o; my $z = 1; my $y := do { $z }; $y = 9; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"9"｣;
is (do { my @o; my $z = 1; my $y := do { 1; $z += 4 }; $y = 9; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"9"｣;
is (do { my @o; my @a = 1,2; my $y := do { @a[0] = 4 }; $y = 9; @o.push: (@a).gist; @o.join("|") }).raku,
    Q｢"[9 2]"｣;
is (do { my @o; my $z = 1; my $y := do unless 0 { $z = 4 }; $y = 9; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"9"｣;
is (do { my @o; my $z = 1; my $y := do given 5 { $z = $_ }; $y = 9; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"9"｣;
is (do { my @o; my $z = 1; my $y := do with 5 { $z = $_ }; $y = 9; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"9"｣;
is (do { my @o; my $z = 1; (do { $z = 4 }) = 9; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"9"｣;
is (do { my @o; my $z = 1; (do { $z = 4 })++; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"5"｣;
is (do { my @o; my $z = 1; sub f($x is rw) { $x = 8 }; f(do { $z = 4 }); @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"8"｣;
is (do { my @o; my $z = 1; my $y := do if 0 { 1 } else { $z = 4 }; $y = 9; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"9"｣;
is (do { my @o; my $z = 1; my $y := try { $z = 4 }; $y = 9; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"9"｣;
is (do { my @o; my $z = 1; my $y := do { my $q = 5 }; $y = 9; @o.push: ($y).gist; @o.join("|") }).raku,
    Q｢"9"｣;
is (do { my @o; my $z = 1; my $y = do { $z = 4 }; $y = 9; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"4"｣;
is (do { my @o; my $z = 1; my @l = do { $z = 4 }; $z = 5; @o.push: (@l).gist; @o.join("|") }).raku,
    Q｢"[4]"｣;
is (do { my @o; my $z = 1; my $l = (do { $z = 4 }, 2); $z = 5; @o.push: ($l).gist; @o.join("|") }).raku,
    Q｢"(5 2)"｣;
is (do { my @o; my $z = 1; .++ for do { $z = 4 }; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"5"｣;
is (do { my @o; my $z = 1; sub f { do { $z = 4 } }; try { f() = 7 }; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"4"｣;
is (do { my @o; my $z = 1; my &f = { do { $z = 4 } }; f() = 7; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"7"｣;
is (do { my @o; my $z = 1; my &f = { if 1 { $z = 4 } }; f() = 7; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"7"｣;
is (do { my @o; my $z = 1; my $y := do { $z //= 4 }; $y = 9; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"9"｣;
is (do { my @o; my %h; my $y := do { %h<a> = 4 }; $y = 9; @o.push: (%h).gist; @o.join("|") }).raku,
    Q｢"\{a => 9}"｣;
is (do { my @o; my $z = 1; my $y := do { $z++ }; try { $y = 9 }; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"2"｣;
is (do { my @o; my $z = 1; my $y := do { ($z = 4) }; $y = 9; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"9"｣;
is (do { my @o; my $z = 1; @o.push: ((do { $z = 4 }).VAR.^name).gist; @o.push: ((do { $z }) =:= $z).gist; @o.join("|") }).raku,
    Q｢"Scalar|True"｣;
is (do { my @o; my $z = 1; my $s = 0; for 1..3 { $s += do { $z = $_ } }; @o.push: ($s).gist; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"6|3"｣;
is (do { my @o; my @a = 1,2; my @b := do { @a = 3,4 }; @b[0] = 9; @o.push: (@a).gist; @o.join("|") }).raku,
    Q｢"[9 4]"｣;
is (do { my @o; class RowXdotail38 { has $.x is rw }; my $a = RowXdotail38.new; my $y := do { $a.x = 4 }; $y = 7; @o.push: ($a.x).gist; @o.join("|") }).raku,
    Q｢"7"｣;
is (do { my @o; class RowXdotail39 { has $.x is rw; method m { $.x = 4 } }; my $a = RowXdotail39.new; my $y := $a.m; try { $y = 7 }; @o.push: ($a.x).gist; @o.join("|") }).raku,
    Q｢"4"｣;
is (do { my @o; my $z = 1; my @r = (1,2).map({ $z = $_ }); @o.push: (@r).gist; @o.join("|") }).raku,
    Q｢"[1 2]"｣;
is (do { my @o; my $z = 1; my @r = do for 1,2 { $z = $_ }; @o.push: (@r).gist; @o.join("|") }).raku,
    Q｢"[2 2]"｣;
is (do { my @o; my $z = 1; my $r = do for 1,2 { $z = $_ }; @o.push: ($r).gist; @o.join("|") }).raku,
    Q｢"(2 2)"｣;
is (do { my @o; my $z = 1; my $r = (gather { take $z = 4; take $z = 5 }); @o.push: ($r).gist; @o.join("|") }).raku,
    Q｢"(4 5)"｣;
is (do { my @o; my $z = 1; @o.push: ((3,4).first({ $z = $_ })).gist; @o.push: ((3,4).grep({ $z = $_ })).gist; @o.join("|") }).raku,
    Q｢"3|(3 4)"｣;
is (do { my @o; my $z = 0; @o.push: ((1,2,3).map({ $z = $_ + $z }).join(",")).gist; @o.join("|") }).raku,
    Q｢"1,3,6"｣;
is (do { my @o; my $z = 1; my @a; (do { $z }) = 9; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"9"｣;
is (do { my @o; my $z = 1; (if 1 { $z }) = 9; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"9"｣;
is (do { my @o; my $z = 1; (try { $z }) = 9; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"9"｣;
is (do { my @o; my $z = 1; do { $z } = 9; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"9"｣;
is (do { my @o; my $z = 1; (do $z) = 9; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"9"｣;
is (do { my @o; my $z = 1; (do if 1 { $z }) = 9; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"9"｣;
is (do { my @o; my @a; (do { @a[0] }) = 9; @o.push: (@a).gist; @o.join("|") }).raku,
    Q｢"[9]"｣;
is (do { my @o; my @a; (do { @a }) = 9,8; @o.push: (@a).gist; @o.join("|") }).raku,
    Q｢"[9 8]"｣;
is (do { my @o; my $z = 1; (try $z = 4) = 9; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"9"｣;
is (do { my @o; my $z = 1; try { (do { 5 }) = 9 }; @o.push: ($!.message).gist; @o.join("|") }).raku,
    Q｢"Cannot modify an immutable Int (5)"｣;
is (do { my @o; my $z = 1; (do given 5 { $z }) = 9; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"9"｣;
is (do { my @o; my $z = 1; (do { $z }) += 9; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"10"｣;
is (do { my @o; my $z = 1; my @a = 1,2; my &f = { if 1 { @a[0] } }; f() = 7; @o.push: (@a).gist; @o.join("|") }).raku,
    Q｢"[7 2]"｣;
is (do { my @o; class RowXdotail215 { has $.x is rw }; my $a = RowXdotail215.new; my $y := do { $a.x += 4 }; $y = 7; @o.push: ($a.x).gist; @o.join("|") }).raku,
    Q｢"7"｣;
is (do { my @o; class RowXdotail216 { has @.x is rw }; my $a = RowXdotail216.new; my $y := do { $a.x = 4,5 }; $a.x.push(3); @o.push: ($y).gist; @o.push: ($a.x).gist; @o.join("|") }).raku,
    Q｢"[4 5 3]|[4 5 3]"｣;
is (do { my @o; class RowXdotail217 { has $.x }; my $a = RowXdotail217.new(x => 3); my $y; try { $y := do { $a.x = 4 } }; @o.push: ($!.message).gist; @o.join("|") }).raku,
    Q｢"Cannot modify an immutable Int (3)"｣;
is (do { my @o; my $s = "abc"; my &f = { $s.substr-rw(0,1) = "X" }; @o.push: (f()).gist; @o.push: ($s).gist; @o.join("|") }).raku,
    Q｢"X|Xbc"｣;
is (do { my @o; my $z = 1; my &f = { ($z = 4) }; f() = 7; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"7"｣;
is (do { my @o; my $z = 1; my &f = { $z //= 4 }; f() = 7; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"7"｣;
is (do { my @o; my $z; my $y := do { $z //= 4 }; $y = 7; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"7"｣;
is (do { my @o; my &f = { my $q = 3 }; my $a := f(); my $b := f(); $a = 5; @o.push: ($a, $b).gist; @o.join("|") }).raku,
    Q｢"(5 3)"｣;
is (do { my @o; my &f = { my $q = 3 }; my @l = f(), f(); @l[0] = 9; @o.push: (@l).gist; @o.join("|") }).raku,
    Q｢"[9 3]"｣;
is (do { my @o; my &f = { state $q = 3 }; f() = 7; @o.push: (f()).gist; @o.join("|") }).raku,
    Q｢"7"｣;
is (do { my @o; class RowXdotail226 { has $!x; method m is raw { $!x = 3; }; method n is raw { $!x += 3 }; method g { $!x } }; my $a = RowXdotail226.new; $a.m = 8; @o.push: ($a.g).gist; $a.n = 9; @o.push: ($a.g).gist; @o.join("|") }).raku,
    Q｢"8|9"｣;
is (do { my @o; class RowXdotail227 { has $!x; method m { $!x = 3; }; method g { $!x } }; my $a = RowXdotail227.new; my $y := $a.m; try { $y = 8 }; @o.push: ($a.g).gist; @o.join("|") }).raku,
    Q｢"3"｣;
is (do { my @o; class RowXdotail228 { has $!x = 1; method m { my $y := do { $!x = 3 }; $y = 8; $!x } }; @o.push: (RowXdotail228.new.m).gist; @o.join("|") }).raku,
    Q｢"8"｣;
is (do { my @o; class RowXdotail229 { has $.x is rw = 1; method m { my $y := do { $.x = 3 }; $y = 8; $!x } }; @o.push: (RowXdotail229.new.m).gist; @o.join("|") }).raku,
    Q｢"8"｣;
is (do { my @o; my @a = 1,2; my $y := do { @a[0;0] //= 3 }; @o.push: (@a).gist; @o.join("|") }).raku,
    Q｢"[1 2]"｣;
is (do { my @o; my $z = 1; sub f { my $y := do { $z = 3 }; $y = 8 }; f(); @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"8"｣;
is (do { my @o; my $z = 1; sub f { my $y := try { $z = 3 }; $y = 8 }; f(); @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"8"｣;
is (do { my @o; my $z = 1; sub f { my $y := do { CATCH { }; $z = 3 }; $y = 8 }; f(); @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"8"｣;
is (do { my @o; my $z = 1; sub f { my $y := do $z = 3; $y = 8 }; f(); @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"8"｣;
is (do { my @o; my $z = 1; my $y := do { if 1 { $z = 3 } }; $y = 8; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"8"｣;
is (do { my @o; my $z = 1; my $y := try { if 1 { $z = 3 } }; $y = 8; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"8"｣;
is (do { my @o; my $z = 1; my $y := try { if 1 { $z } }; $y = 8; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"8"｣;
is (do { my @o; my $z = 1; my &f = { given 1 { $z = 4 } }; f() = 7; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"7"｣;
is (do { my @o; my $z = 1; my &f = { given 1 { when 1 { $z = 4 } } }; f() = 7; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"7"｣;
is (do { my @o; my $z = 1; my &f = { $z = 4 if 1 }; f() = 7; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"7"｣;
is (do { my @o; my $z = 1; my &f = { { $z = 4 } }; f() = 7; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"7"｣;
is (do { my @o; my $z = 1; my &f = { try { $z = 4 } }; f() = 7; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"7"｣;
is (do { my @o; my $z = 1; my &f = { with 5 { $z } else { 1 } }; f() = 7; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"7"｣;
is (do { my @o; my @a = 3,1,2; @o.push: (@a.sort({ my $q = -$_ })).gist; @o.push: (@a.first({ my $q = $_ == 1 })).gist; @o.join("|") }).raku,
    Q｢"(3 2 1)|1"｣;
is (do { my @o; my $z = 0; my &f = { $z = 4; }; my @r = f(), f(); $z = 9; @o.push: (@r).gist; my $r = f(); $z = 1; @o.push: ($r).gist; @o.join("|") }).raku,
    Q｢"[4 4]|4"｣;
is (do { my @o; my $z = 0; my &f = { if 1 { $z = 4 } }; my $l = (f(), 2); $z = 9; @o.push: ($l).gist; @o.join("|") }).raku,
    Q｢"(9 2)"｣;
is (do { my @o; my $r = do { my @a = 1,2; @a.elems }; @o.push: ($r).gist; @o.push: ((do { my $x = 5 }).^name).gist; @o.push: ((try { my $x = 5 }).^name).gist; @o.join("|") }).raku,
    Q｢"2|Int|Int"｣;
is (do { my @o; my $z = 1; my &f = -> \x { x = 3 }; f(do { $z }); @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"3"｣;
is (do { my @o; my $z = 1; (-> \x { x = 3 })(do { $z }); @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"3"｣;
is (do { my @o; my $z = 1; (-> \x { x = 3 })(do { $z = 4 }); @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"3"｣;
is (do { my @o; my $z = 1; (-> $x is rw { $x = 3 })(try { $z }); @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"3"｣;
is (do { my @o; my $z = 1; sub f(\x) { x = 3 }; f(try { $z }); f(do if 1 { $z }); @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"3"｣;
is (do { my @o; my $z = 1; class RowXdotail254 { method f(\x) { x = 3 } }; RowXdotail254.f(do { $z }); @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"3"｣;
is (do { my @o; my $z = 1; my @a = 5; (do { @a })[0] = 3; (do { @a })[0] += 3; (do { @a[0] })++; @o.push: (@a).gist; @o.join("|") }).raku,
    Q｢"[7]"｣;
is (do { my @o; my $z = 1; (do { $z }) .= succ; @o.push: ($z).gist; (try { $z }) //= 3; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"2|2"｣;
is (do { my @o; my $z = 1; sub f is rw { try { $z } }; f() = 5; @o.push: ($z).gist; sub g is rw { do { $z = 3 } }; g() = 6; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"5|6"｣;
is (do { my @o; my $z = 1; sub f is rw { if 0 { 1 } else { $z = 4 } }; f() = 5; @o.push: ($z).gist; sub g is rw { given 1 { $z = 8 } }; g() = 6; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"5|6"｣;
is (do { my @o; my $z = 1; sub f is rw { $z = 4 if 1 }; f() = 5; @o.push: ($z).gist; sub g is rw { { $z = 8 } }; g() = 6; @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"5|6"｣;
is (do { my @o; my @r = do { my $x = 3; $x }, 4; @o.push: (@r).gist; my $h = { a => do { my $z = 4 } }; @o.push: ($h).gist; @o.join("|") }).raku,
    Q｢"[3 4]|\{a => 4}"｣;
is (do { my @o; my &g = { my @x = 1,2 }; my $a := g(); $a.push(3); @o.push: ($a).gist; @o.push: (g()).gist; @o.join("|") }).raku,
    Q｢"[1 2 3]|[1 2]"｣;
is (do { my @o; my $i = 0; my @c = gather { while $i < 3 { take do { $i++; $i } } }; @o.push: (@c).gist; @o.join("|") }).raku,
    Q｢"[1 2 3]"｣;
is (do { my @o; my $n = 0; my @l; @l.push(do { $n = $n + 1 }) for ^3; @o.push: (@l).gist; $n = 9; @o.push: (@l).gist; @o.join("|") }).raku,
    Q｢"[1 2 3]|[1 2 3]"｣;
is (do { my @o; my $n = 0; my @l = (^3).map: { if 1 { $n = $_ } }; @o.push: (@l).gist; @o.push: ((^3).map({ if $_ { $n = $_ } else { 5 } }).List).gist; @o.join("|") }).raku,
    Q｢"[0 1 2]|(5 1 2)"｣;
is (do { my @o; my %h; my &f = { if 1 { %h<a> } }; f() = 4; @o.push: (%h).gist; my $v = { if 1 { %h<b> } }(); @o.push: (%h).gist; @o.join("|") }).raku,
    Q｢"\{a => 4}|\{a => 4}"｣;
is (do { my @o; my $z = 1; sub g is rw { $z }; my &f = -> \x { x = 3 }; f(g()); @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"3"｣;
is (do { my @o; my $z = 1; sub g is rw { $z }; (-> \x { x = 3 })(g()); @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"3"｣;
is (do { my @o; my $z = 1; sub g is rw { $z }; class RowXargc3 { method f(\x) { x = 3 } }; RowXargc3.f(g()); @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"3"｣;
is (do { my @o; my $z = 1; sub g is rw { $z }; sub f(\x) { x = 3 }; f(g()); @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"3"｣;
is (do { my @o; my $z = 1; sub g is rw { $z }; sub f(\x) { x = 3 }; f((g())); @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"3"｣;
is (do { my @o; my $z = 1; sub f(\x) { x = 3 }; f(do if 1 { $z }); @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"3"｣;
is (do { my @o; my $z = 1; sub f(\x) { x = 3 }; f(do $z); @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"3"｣;
is (do { my @o; my $z = 1; sub f(\x) { x = 3 }; f(do given 1 { $z }); @o.push: ($z).gist; @o.join("|") }).raku,
    Q｢"3"｣;
is (do { my @o; my $n = 0; my @l; @l.push(do { $n = $n + 1 }) for ^3; push @l, do { $n }; my @m = do { $n }, 2; $n = 9; @o.push: (@l, @m).gist; @o.join("|") }).raku,
    Q｢"([1 2 3 3] [3 2])"｣;
is (do { my @o; my $n = 5; @o.push: ((do { $n }).VAR.^name).gist; say(do { $n }); @o.push: (max(do { $n }, 3)).gist; @o.push: (abs(do { $n })).gist; @o.push: ("x" x do { $n }).gist; @o.join("|") }).raku,
    Q｢5
"Scalar|5|5|xxxxx"｣;
is (do { my @o; my $n = 5; sub f($x) { $x.VAR.^name ~ $x.^name }; @o.push: (f(do { $n })).gist; sub g(*@a) { @a.raku }; @o.push: (g(do { $n }, 2)).gist; sub h($x is copy) { $x++; $x }; @o.push: (h(do { $n }), $n).gist; @o.join("|") }).raku,
    Q｢"ScalarInt|[5, 2]|(6 5)"｣;
is (do { my @o; my @a = 1,2; sub f(@x) { @x.elems }; @o.push: (f(do { @a })).gist; sub g(*@x) { @x.elems }; @o.push: (g(do { @a })).gist; sub h(**@x) { @x.elems }; @o.push: (h(do { @a })).gist; my $s = [1,2,3]; @o.push: (g(do { $s })).gist; @o.join("|") }).raku,
    Q｢"2|2|1|1"｣;
is (do { my @o; my $n = 5; multi m(Int $x) { "I" }; multi m(Str $x) { "S" }; @o.push: (m(do { $n })).gist; @o.push: (m(try { $n })).gist; @o.push: (m(do if 1 { "x" })).gist; @o.join("|") }).raku,
    Q｢"I|I|S"｣;
is (do { my @o; my $n = 5; class RowXargc15 { has $.v; }; my $a = RowXargc15.new(v => do { $n }); $n = 6; @o.push: ($a.v).gist; my $l = (do { $n }).Str; @o.push: ($l).gist; @o.push: (do { $n } eq "6").gist; @o.join("|") }).raku,
    Q｢"5|6|True"｣;
is (do { my @o; my $n = 5; my @r = (1..3).map({ f2(do { $n + $_ }) }); sub f2($x) { $x * 2 }; @o.push: (@r).gist; @o.push: (sprintf("%d", do { $n })).gist; @o.push: ([+] do { $n }, do { 3 }).gist; @o.join("|") }).raku,
    Q｢"[12 14 16]|5|8"｣;
