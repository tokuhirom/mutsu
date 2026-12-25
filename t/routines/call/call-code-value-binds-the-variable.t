use Test;

# The Method, Sub or block a call goes through hands the variable over.
# https://github.com/tokuhirom/mutsu/issues/24081
plan 56;

is (do { my @o; my $f = -> $x is rw { $x++ }; my $n = 1; $n.&($f); @o.push: ($n).gist;; @o.join("|") }).raku,
    Q｢"2"｣;
is (do { my @o; my $f = -> $x is rw, $y { $x += $y }; my $n = 1; 5 R[&($f)] $n; @o.push: ($n).gist; 1 [&($f)] 5; CATCH { default { @o.push: (.^name).gist; } }; @o.join("|") }).raku,
    Q｢Nil｣;
is (do { my @o; my &f = -> $x is rw { $x++ }; my $n = 1; $n.&f; @o.push: ($n).gist; f($n); @o.push: ($n).gist; $n.&(&f); @o.push: ($n).gist;; @o.join("|") }).raku,
    Q｢"2|3|4"｣;
is (do { my @o; my %d = a => -> $x is rw { $x++ }; my $n = 1; $n.&(%d<a>); @o.push: ($n).gist; %d<a>($n); @o.push: ($n).gist;; @o.join("|") }).raku,
    Q｢"2|3"｣;
is (do { my @o; my @d = -> $x is rw { $x++ },; my $n = 1; $n.&(@d[0]); @o.push: ($n).gist; @d[0]($n); @o.push: ($n).gist;; @o.join("|") }).raku,
    Q｢"2|3"｣;
is (do { my @o; sub mk { -> $x is rw { $x++ } }; my $n = 1; $n.&(mk()); @o.push: ($n).gist; mk()($n); @o.push: ($n).gist;; @o.join("|") }).raku,
    Q｢"2|3"｣;
is (do { my @o; my $f = -> \x { x = 9 }; my @a = 1,2; @a[0].&($f); @o.push: (@a).gist; my %h; %h<a>.&($f); @o.push: (%h).gist;; @o.join("|") }).raku,
    Q｢"[9 2]|\{a => 9}"｣;
is (do { my @o; my $f = -> \x, $y { x += $y }; my $n = 1; $n.&($f, 4); @o.push: ($n).gist; $n.&($f)(1); CATCH { default { @o.push: ("err").gist; } }; @o.join("|") }).raku,
    Q｢Nil｣;
is (do { my @o; my $f = -> $x { $x = 1 }; my $n = 2; try { $n.&($f) }; @o.push: ($!.^name).gist; @o.push: ($n).gist;; @o.join("|") }).raku,
    Q｢"X::AdHoc|2"｣;
is (do { my @o; my $f = -> $_ { .Str ~ "x" }; @o.push: (5.&($f)).gist; @o.push: ((1,2).&($f)).gist; @o.push: ([1,2].&($f)).gist;; @o.join("|") }).raku,
    Q｢"5x|1 2x|1 2x"｣;
is (do { my @o; my $f = *+1; @o.push: (5.&($f)).gist; my $g = { $_ * 2 }; @o.push: (5.&($g)).gist; my $h = { $^a * 3 }; @o.push: (5.&($h)).gist;; @o.join("|") }).raku,
    Q｢"6|10|15"｣;
is (do { my @o; my $f = { $_++ }; my $n = 1; $n.&($f); @o.push: ($n).gist; $f($n); @o.push: ($n).gist;; @o.join("|") }).raku,
    Q｢"2|3"｣;
is (do { my @o; class B1 { has $.v is rw; method bump(\SELF:) { SELF = B1.new(v => SELF.v + 1) } }; my $m = B1.^lookup("bump"); my $a = B1.new(v => 1); $m($a); @o.push: ($a.v).gist; $a.&($m); @o.push: ($a.v).gist;; @o.join("|") }).raku,
    Q｢"2|3"｣;
is (do { my @o; class B2 { has $.v is rw; method bump(\SELF:) { SELF = B2.new(v => SELF.v + 1) } }; my $m = B2.^lookup("bump"); my @a = B2.new(v => 1), 2; $m(@a[0]); @o.push: (@a[0].v).gist; @a[0].&($m); @o.push: (@a[0].v).gist; @a[0].&(B2.^lookup("bump")); @o.push: (@a[0].v).gist;; @o.join("|") }).raku,
    Q｢"2|3|4"｣;
is (do { my @o; my $m = method (\SELF:) { SELF = 7 }; my $n = 1; $n.$m; @o.push: ($n).gist; $n = 1; $n.&($m); @o.push: ($n).gist; $n = 1; $m($n); @o.push: ($n).gist; my @a = 1,2; $m(@a[1]); @o.push: (@a).gist;; @o.join("|") }).raku,
    Q｢"7|7|7|[1 7]"｣;
is (do { my @o; my $n = 1; my $f = sub ($x is copy) { $x = 4; $x }; @o.push: ($n.&($f), $n).gist;; @o.join("|") }).raku,
    Q｢"(4 1)"｣;
is (do { my @o; my $n = 1; my $f = sub (|c) { c[0] = 4 }; $n.&($f); @o.push: ($n).gist; my $g = sub (*@a) { @a[0] = 5 }; $n.&($g); @o.push: ($n).gist; my $h = sub (**@a) { @a[0] = 6 }; $n.&($h); @o.push: ($n).gist;; @o.join("|") }).raku,
    Q｢"4|4|4"｣;
is (do { my @o; my $o = 0; my $f = -> $x { $o = $x }; (++$o).&($f); @o.push: ($o).gist; my @l; my $g = -> $x { @l.push($x) }; .&($g) for 1..3; @o.push: (@l).gist;; @o.join("|") }).raku,
    Q｢"1|[1 2 3]"｣;
is (do { my @o; my $n = 1; my $f = -> $x is rw { $x++ }; $n.&{ $_ = 5 }; @o.push: ($n).gist; ($n).&($f); @o.push: ($n).gist; for $n { .&($f) }; @o.push: ($n).gist;; @o.join("|") }).raku,
    Q｢"5|6|7"｣;
is (do { my @o; my $s = "abc"; my $f = -> $x is rw { $x ~~ s/b/X/ }; $s.&($f); @o.push: ($s).gist; my $g = { s/a/Y/ }; $s.&($g); @o.push: ($s).gist;; @o.join("|") }).raku,
    Q｢"aXc|YXc"｣;
is (do { my @o; class C4 { has $.v is rw = 1; method t($f) { $!v.&($f); $f($!v); $!v } }; @o.push: (C4.new.t(-> $x is rw { $x += 2 })).gist; my $o = C4.new; $o.v.&(-> $x is rw { $x = 8 }); @o.push: ($o.v).gist; my $f = -> $x is rw { $x = 9 }; $o.v.&($f); @o.push: ($o.v).gist;; @o.join("|") }).raku,
    Q｢"5|8|9"｣;
is (do { my @o; multi m1(Int $x is rw) { $x++ }; multi m1(Str $x is rw) { $x ~= "z" }; my $f = &m1; my $n = 1; $n.&($f); @o.push: ($n).gist; my $s = "a"; $s.&($f); @o.push: ($s).gist; $f($s); @o.push: ($s).gist;; @o.join("|") }).raku,
    Q｢"2|az|azz"｣;
is (do { my @o; my $n = 1; my $f = -> $x is rw { $x++ }; $n.?&($f); CATCH { default { @o.push: ("err").gist; } }; @o.push: ($n).gist;; @o.join("|") }).raku,
    Q｢"2"｣;
is (do { my @o; my &op = -> $x is rw, $y { $x += $y }; my $n = 1; $n [&op] 5; @o.push: ($n).gist; 5 R[&op] $n; @o.push: ($n).gist;; @o.join("|") }).raku,
    Q｢"6|11"｣;
is (do { my @o; my $f = -> $x is rw, $y { $x += $y }; my @a = 1,2; @a[0] [&($f)] 5; @o.push: (@a).gist; 5 R[&($f)] @a[1]; @o.push: (@a).gist;; @o.join("|") }).raku,
    Q｢"[6 2]|[6 7]"｣;
is (do { my @o; my $k = 0; sub g { $k++; -> $x { $x } }; my $n = do { $k += 10; 3 }; @o.push: ($n.&(g())).gist; @o.push: ($k).gist; my @z; sub a { @z.push("a"); 1 }; sub b { @z.push("b"); -> $x { $x } }; a().&(b()); @o.push: (@z).gist;; @o.join("|") }).raku,
    Q｢"3|11|[a b]"｣;
is (do { my @o; my @a = 1,2; my $f = -> @x { @x.push(3) }; @a.&($f); @o.push: (@a).gist; my %h; my $g = -> %x { %x<a> = 1 }; %h.&($g); @o.push: (%h).gist; $f(@a); @o.push: (@a).gist;; @o.join("|") }).raku,
    Q｢"[1 2 3]|\{a => 1}|[1 2 3 3]"｣;
is (do { my @o; constant K = 5; my $f = -> $x is rw { $x++ }; try { K.&($f) }; @o.push: ($!.^name).gist; try { 5.&($f) }; @o.push: ($!.^name).gist; try { $f(5) }; @o.push: ($!.^name).gist;; @o.join("|") }).raku,
    Q｢"X::Parameter::RW|X::Parameter::RW|X::Parameter::RW"｣;
is (do { my @o; my $m = method (\SELF:) { SELF = 7 }; my $n = 1; $n.$m; @o.push: ($n).gist; $n = 1; $n.&($m); @o.push: ($n).gist; $n = 1; $m($n); @o.push: ($n).gist; my @a = 1,2; $m(@a[1]); @o.push: (@a).gist; $m(@a[5]); @o.push: (@a).gist;; @o.join("|") }).raku,
    Q｢"7|7|7|[1 7]|[1 7 (Any) (Any) (Any) 7]"｣;
is (do { my @o; my $m = method ($s is rw:) { $s++ }; my $n = 1; $n.$m; @o.push: ($n).gist; $m($n); @o.push: ($n).gist; my %h = a => 1; %h<a>.$m; @o.push: (%h).gist; my $k = method ($s is raw: $y) { $s += $y }; $n.$k(5); @o.push: ($n).gist; $k($n, 5); @o.push: ($n).gist;; @o.join("|") }).raku,
    Q｢"2|3|\{a => 2}|8|13"｣;
is (do { my @o; my $m = method (\SELF:) { SELF = 7 }; try { $m(5) }; @o.push: ($!.^name).gist; try { 5.$m }; @o.push: ($!.^name).gist; constant K = 5; try { K.$m }; @o.push: ($!.^name).gist; @o.push: (K).gist;; @o.join("|") }).raku,
    Q｢"X::Assignment::RO|X::Assignment::RO|X::Assignment::RO|5"｣;
is (do { my @o; my &m = method (\SELF:) { SELF = 7 }; my $n = 1; $n.&m; @o.push: ($n).gist; $n = 2; m($n); @o.push: ($n).gist; my @a = 1,2; @a[0].&m; @o.push: (@a).gist;; @o.join("|") }).raku,
    Q｢"7|7|[7 2]"｣;
is (do { my @o; my $f = -> $x is rw { $x++ }; my @a = [1,2],[3,4]; @a[1][0].&($f); @o.push: (@a).gist; my %h = a => {b => 1}; %h<a><b>.&($f); @o.push: (%h).gist; my $i = 1; @a[$i][$i].&($f); @o.push: (@a).gist;; @o.join("|") }).raku,
    Q｢"[[1 2] [4 4]]|\{a => \{b => 2}}|[[1 2] [4 5]]"｣;
is (do { my @o; my $f = -> $x is rw, :$by = 1 { $x += $by }; my $n = 1; $n.&($f, :by(3)); CATCH { default { @o.push: ("e").gist; } }; @o.join("|") }).raku,
    Q｢Nil｣;
is (do { my @o; my $f = -> $x is rw, :$by = 1 { $x += $by }; my $n = 1; $f($n, :by(3)); @o.push: ($n).gist; $n.$f(:by(4)); @o.push: ($n).gist;; @o.join("|") }).raku,
    Q｢"4|8"｣;
is (do { my @o; my @l = 1,2,3; my $f = -> $x is rw { $x *= 2 }; .&($f) for @l; @o.push: (@l).gist; @l.map({ .&($f) }); @o.push: (@l).gist; for @l -> $e is rw { $e.&($f) }; @o.push: (@l).gist;; @o.join("|") }).raku,
    Q｢"[2 4 6]|[4 8 12]|[8 16 24]"｣;
is (do { my @o; my $n = 1; my $f = { $_++ }; $n.$f; @o.push: ($n).gist; $n.$f(); @o.push: ($n).gist; my $g = { .Str }; @o.push: ($n.$g).gist;; @o.join("|") }).raku,
    Q｢"2|3|3"｣;
is (do { my @o; class D1 { method x($k) { $k.uc } }; my $m = D1.^lookup("x"); @o.push: (D1.$m("a")).gist; @o.push: (D1.new.$m("b")).gist; my $w = "x"; @o.push: (D1."$w"("c")).gist;; @o.join("|") }).raku,
    Q｢"A|B|C"｣;
is (do { my @o; my $m = "uc"; try { "abc".$m }; @o.push: ($!.^name).gist; @o.push: ("abc"."$m"()).gist; my $c = Str; @o.push: (5.$c.^name).gist;; @o.join("|") }).raku,
    Q｢"X::Method::NotFound|ABC|Str"｣;
is (do { my @o; my @m = "Str", "raku"; @o.push: (5."@m[0]"()).gist; @o.push: ((1,2).&(List).^name).gist; @o.push: (5.&(Str).raku).gist; @o.push: ("5".&(Int).raku).gist;; @o.join("|") }).raku,
    Q｢"5|List|\"5\"|5"｣;
is (do { my @o; my $n = 5; my sub a { @o.push("a"); $n }; my sub b { @o.push("b"); -> $x { $x } }; @o.push: (a().&(b())).gist; @o.push: (@o).gist; @o = (); @o.push: (a() R[&(b())] 1).gist; CATCH { default { @o.push: (@o).gist; } }; @o.join("|") }).raku,
    Q｢Nil｣;
is (do { my @o; my $n = 5; my $f = -> $x { $x }; my $r = ($n = 6).&($f); @o.push: ($r).gist; my $q := $n.&(-> \x { x }); @o.push: ($q).gist; @o.push: (($n++).&($f)).gist; @o.push: ($n).gist;; @o.join("|") }).raku,
    Q｢"6|6|6|7"｣;
is (do { my @o; my $f = -> $x is rw { $x++ }; my ($p, $q) = 1, 2; ($p < $q ?? $p !! $q).&($f); @o.push: ($p, $q).gist; my @a = 3,4; @a.tail.&(-> $x { @o.push: ($x).gist; }); @o.join("|") }).raku,
    Q｢"(2 2)|4"｣;
is (do { my @o; my $f = -> $a, $b { "$a$b" }; @o.push: (1 R[&($f)] 2).gist; @o.push: (1 RR[&($f)] 2).gist; @o.push: ((1,2) X[&($f)] (3,4)).gist; @o.push: ((1,2) ZR[&($f)] (3,4)).gist; @o.push: ((1,2) RZ[&($f)] (3,4)).gist;; @o.join("|") }).raku,
    Q｢"21|12|(13 14 23 24)|(31 42)|(31 42)"｣;
is (do { my @o; sub f($x is rw) { $x++ }; my $n = 1; f(($n)); @o.push: ($n).gist; my @a = 1,2; f((@a[0])); @o.push: (@a).gist; my $f = &f; $f(($n)); @o.push: ($n).gist; $f((@a[0])); @o.push: (@a).gist; $f((($n))); @o.push: ($n).gist;; @o.join("|") }).raku,
    Q｢"2|[2 2]|3|[3 2]|4"｣;
is (do { my @o; class E1 { has $.n is rw = 1; method m($f) { self.n.&($f); $.n.&($f); $!n } }; @o.push: (E1.new.m(-> $x is rw { $x++ })).gist; @o.join("|") }).raku,
    Q｢"3"｣;
is (do { my @o; my $o = class { method CALL-ME(\x) { x = 3 } }.new; my $n = 1; $n.&($o); @o.push: ($n).gist; $o($n); @o.push: ($n).gist; $n.$o; @o.push: ($n).gist;; @o.join("|") }).raku,
    Q｢"3|3|3"｣;
is (do { my @o; class G1 { has $.v is rw; multi method b(\SELF:) { SELF = 4 }; multi method b(\SELF: $x) { SELF = $x } }; my $m = G1.^lookup("b"); my $a = G1.new; $m($a); @o.push: ($a).gist; $a = G1.new; $m($a, 9); @o.push: ($a).gist; $a = G1.new; $a.$m(8); @o.push: ($a).gist;; @o.join("|") }).raku,
    Q｢"4|9|8"｣;
is (do { my @o; class H1 { submethod s(\SELF:) { SELF = 4 }; method !p(\SELF:) { SELF = 5 }; method go { my $x = H1.new; $x!p; $x } }; @o.push: (H1.go).gist; my $m = H1.^lookup("s"); my $a = H1.new; $a.$m; @o.push: ($a).gist;; @o.join("|") }).raku,
    Q｢"5|4"｣;
is (do { my @o; my @a = 1,2,3; my @b; @b.push((@a[0,1])); @o.push: (@b.raku).gist; @b.append((@a[0,1])); @o.push: (@b.raku).gist; sub s(*@x) { @x.raku }; @o.push: (s((@a[0,1])), s((@a[0]), (@a[1,2]))).gist;; @o.join("|") }).raku,
    Q｢"[(1, 2),]|[(1, 2), 1, 2]|([1, 2] [1, 2, 3])"｣;
is (do { my @o; my %h = a => 1; sub f(*%n, *@p) { %n.raku ~ @p.raku }; @o.push: (f((%h<a>)), f((%h<a>:p))).gist; my @p = (a => 1),; @o.push: (f((@p[0]))).gist;; @o.join("|") }).raku,
    Q｢"(\{}[1] \{}[:a(1)])|\{}[:a(1)]"｣;
is (do { my @o; my @a = [1,2],[3,4]; sub s(*@x) { @x.raku }; sub o(+@x) { @x.raku }; @o.push: (s((@a[0])), o((@a[0])), o((@a[0,1]))).gist; sub r(\x) { x = 5 }; r((@a[0])); @o.push: (@a).gist; r((@a[1][0])); @o.push: (@a).gist;; @o.join("|") }).raku,
    Q｢"([[1, 2],] [[1, 2],] [[1, 2], [3, 4]])|[5 [3 4]]|[5 [5 4]]"｣;
is (do { my @o; my %h; sub r($x is rw) { $x = 5 }; r((%h<a>)); @o.push: (%h).gist; r((%h<b><c>)); @o.push: (%h.sort).gist; sub q($x) { $x }; q((%h<z>)); @o.push: (%h.elems).gist;; @o.join("|") }).raku,
    Q｢"\{a => 5}|(a => 5 b => \{c => 5})|2"｣;
is (do { my @o; my @a = 1,2; class P { method m($x is rw) { $x++ } }; P.new.m((@a[0])); @o.push: (@a).gist; my $p = P.new; $p.m((@a[1])); @o.push: (@a).gist; my $f = -> $x is rw { $x++ }; $f((@a[0])); @o.push: (@a).gist;; @o.join("|") }).raku,
    Q｢"[2 2]|[2 3]|[3 3]"｣;
is (do { my @o; my @a = 3,1; @o.push: (max((@a[0,1])), min((@a[0])), ((@a[0]), 4).raku, [+] (@a[0,1])).gist;; @o.join("|") }).raku,
    Q｢"(3 3 (3, 4) 4)"｣;
is (do { my @o; my @a[2;2] = (1,2),(3,4); sub r($x is rw) { $x = 9 }; r((@a[1;0])); @o.push: (@a).gist;; @o.join("|") }).raku,
    Q｢"[[1 2]\n [9 4]]"｣;
