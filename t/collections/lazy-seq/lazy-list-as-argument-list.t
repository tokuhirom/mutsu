use Test;

# A lazy list that ends gives one argument for each of its elements.
# https://github.com/tokuhirom/mutsu/issues/24083
plan 15;

is (do { my @o; sub f(*@x) { @x.is-lazy }; @o.push: (f(1, |(lazy 1,2))).gist;; @o.join("|") }).raku,
    Q｢"False"｣;
is (do { my @o; sub g(+@x) { @x.is-lazy }; @o.push: (g(|(lazy 1,2))).gist;; @o.join("|") }).raku,
    Q｢"False"｣;
is (do { my @o; sub h(|c) { c.elems }; @o.push: (h(|(lazy 1,2,3))).gist;; @o.join("|") }).raku,
    Q｢"3"｣;
is (do { my @o; my @a; @a.push(|(lazy 1,2)); @o.push: (@a.is-lazy, @a.elems).gist;; @o.join("|") }).raku,
    Q｢"(False 2)"｣;
is (do { my @o; my @a; @a.append(|(lazy 1,2)); @o.push: (@a.is-lazy).gist; my @b = |(lazy 1,2), 3; @o.push: (@b.is-lazy).gist;; @o.join("|") }).raku,
    Q｢"False|True"｣;
is (do { my @o; my @n = 1..5; my @l = @n.lazy.map(* + 1); sub s(*@x) { @x.elems }; @o.push: (s(|@l)).gist; sub s5($a,$b,$c,$d,$e) { $a + $e }; @o.push: (s5(|@l)).gist; @o.push: (s5(|@n.lazy.map(* * 2))).gist;; @o.join("|") }).raku,
    Q｢"5|8|12"｣;
is (do { my @o; my $log = ""; my @l = lazy gather { for 1..3 { $log ~= $_; take $_ } }; sub s3($a,$b,$c) { $log }; @o.push: (s3(|@l)).gist; @o.push: (@l.elems).gist;; @o.join("|") }).raku,
    Q｢"123|3"｣;
is (do { my @o; my @l = lazy 1,2; my @p = lazy (a => 1),(b => 2); sub n(*%h, *@p) { %h.elems ~ @p.elems }; @o.push: (n(|@p)).gist; @o.push: (n(|@l)).gist;; @o.join("|") }).raku,
    Q｢"02|02"｣;
is (do { my @o; my @l = lazy 1,2; sub r($a is rw, $b) { $a = 9; $b }; @o.push: (r(|@l)).gist; @o.push: (@l.head(2)).gist;; @o.join("|") }).raku,
    Q｢"2|(9 2)"｣;
is (do { my @o; my @l = lazy 1,2; class M10 { method m($a, $b) { $a - $b }; method s(*@x) { @x.sum } }; @o.push: (M10.m(|@l), M10.new.s(|@l, 4), M10."m"(|@l)).gist;; @o.join("|") }).raku,
    Q｢"(-1 7 -1)"｣;
is (do { my @o; sub f(*@x) { @x[3] }; my @i = 1..10; @o.push: (f(|@i.lazy)).gist; @o.push: (f(0, |@i.lazy.grep(* %% 2))).gist;; @o.join("|") }).raku,
    Q｢"4|6"｣;
is (do { my @o; my @l = lazy 1,2,3; class L1 { method m($x,$y,$z) { $x+$y+$z } }; @o.push: (L1.m(|@l)).gist; my &f = -> $a, $b, $c { $a ~ $b ~ $c }; @o.push: (f(|@l)).gist; my $f = &f; @o.push: ($f(|@l)).gist;; @o.join("|") }).raku,
    Q｢"6|123|123"｣;
is (do { my @o; my @l = lazy 1,2,3; multi q($x) { 1 }; multi q($x,$y,$z) { 3 }; @o.push: (q(|@l)).gist; @o.push: (max(|@l)).gist; @o.push: ("%d-%d-%d".sprintf(|@l)).gist; my $l = lazy (4,5,6); sub three($x,$y,$z) { $x+$y+$z }; @o.push: (three(|$l)).gist;; @o.join("|") }).raku,
    Q｢"3|3|1-2-3|15"｣;
is (do { my @o; my @m = lazy 1,2,3; @o.push: ([+] |@m).gist; @o.push: ([+] @m).gist; @o.push: ([max] |(lazy 4,9,2), 5).gist; @o.push: ([~] |(lazy 1,2).map(*+1)).gist; @o.push: ([\+] |(lazy 1,2,3)).gist;; @o.join("|") }).raku,
    Q｢"6|6|9|23|(1 3 6)"｣;
is (do { my @o; @o.push: (([+] |(1,2,3)), ([+] |(1,2),|(3,4)), ([~] 0, |(lazy 1,2)), ([+]() )).gist;; @o.join("|") }).raku,
    Q｢"(6 10 012 0)"｣;
