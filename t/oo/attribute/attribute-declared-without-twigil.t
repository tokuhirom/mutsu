use Test;

# `has $a` declares the private attribute `$!a`, and `$a` is another spelling of
# it in the class body.
plan 75;

is (do { class A1 { has $a = 1; method m { $a++; 0 }; method g { $!a } }; my $x = A1.new; $x.m; $x.m; $x.g }).raku,
    Q｢3｣;
is (do { class A2 { has $a = 1; method m($a) { $a }; method g { $!a } }; A2.new.m(5) }).raku,
    Q｢5｣;
is (do { class A3 { has $a = 1; method m { my $a = 7; $a++; $a ~ $!a } }; A3.new.m }).raku,
    Q｢"81"｣;
is (do { my $a = 50; class A4 { method m { $a++ }; has $a = 1; method g { $!a } }; my $x = A4.new; $x.m; $x.g ~ $a }).raku,
    Q｢"151"｣;
is (do { class A5 { has $a = 1; method m { { my $a = 3; $a++ }; $a++; $!a } }; A5.new.m }).raku,
    Q｢2｣;
is (do { class A6 { has $a = 1; method m { my $f = { $a++ }; $f(); $f(); $!a } }; A6.new.m }).raku,
    Q｢3｣;
is (do { class A7 { has $a = 1; method m { my $f = -> $a { $a + 1 }; $f(10) ~ $a } }; A7.new.m }).raku,
    Q｢"111"｣;
is (do { class A8 { has $a = 1; method m { "$a {$a + 1}" } }; A8.new.m }).raku,
    Q｢"1 2"｣;
is (do { class A9 { has $a = 1; submethod BUILD { $a = 9 }; method g { $!a } }; A9.new.g }).raku,
    Q｢9｣;
is (do { class A10 { has $a = 1; has $.b = $a + 1; method g { $!b } }; A10.new.g }).raku,
    Q｢2｣;
is (do { class A11 { has $a = 1; method m { sub inner { $a++ }; inner; $!a } }; A11.new.m }).raku,
    Q｢2｣;
is (do { class A12 { has $a = 1; method m { for 1,2 { $a++ }; $!a } }; A12.new.m }).raku,
    Q｢3｣;
is (do { class A13 { has $a = 1; method m { $a += 4; $!a } }; A13.new.m }).raku,
    Q｢5｣;
is (do { class A14 { has $a = 1; method m { $a .= succ; $!a } }; A14.new.m }).raku,
    Q｢2｣;
is (do { class A15 { has $a = 1; method m { ($a, my $z) = 8, 9; $!a } }; A15.new.m }).raku,
    Q｢8｣;
is (do { sub f($x is rw) { $x = 44 }; class A16 { has $a = 1; method m { f($a); $!a } }; A16.new.m }).raku,
    Q｢44｣;
is (do { class A17 { has $a = 1; method m { s/1/7/ given $a; $!a } }; A17.new.m }).raku,
    Q｢"7"｣;
is (do { class A18 { has $a = 1; method m { $a ~~ s/1/7/; $!a } }; A18.new.m }).raku,
    Q｢"7"｣;
is (do { class A19 { has $a = 1; method m { $a min= 0; $!a } }; A19.new.m }).raku,
    Q｢0｣;
is (do { class A20 { has $a = 1; method m { ++$a; --$a; $a--; $!a } }; A20.new.m }).raku,
    Q｢0｣;
is (do { class A21 { has $a = 1; method m { my $b := $a; $b++; $!a } }; A21.new.m }).raku,
    Q｢2｣;
is (do { class A22 { has $a = 1; method m { $a := 5; $a } }; A22.new.m }).raku,
    Q｢5｣;
is (do { class A23 { has $a; method m { $a //= 5; $!a } }; A23.new.m }).raku,
    Q｢5｣;
is (do { class A24 { has @a; method m { @a.push(1); @a[1] = 2; @a = 3, |@a; @!a } }; A24.new.m }).raku,
    Q｢[3, 1, 2]｣;
is (do { class A25 { has %a; method m { %a<x>++; %a = |%a, y => 1; %!a.elems } }; A25.new.m }).raku,
    Q｢2｣;
is (do { class A26 { has $a = 1; method m { $a++; $!a } }; class B26 is A26 { has $b = 2; method n { $b++; $!b } }; my $x = B26.new; $x.m ~ $x.n }).raku,
    Q｢"23"｣;
is (do { class A27 { has $a = 1; method m { :$a.raku } }; A27.new.m }).raku,
    Q｢":a(1)"｣;
is (do { class A28 { has $a = 1; method m { \($a).raku } }; A28.new.m }).raku,
    Q｢"\\(1)"｣;
is (do { class A29 { has $a = 1; method m { $a.VAR.name } }; A29.new.m }).raku,
    Q｢"\$!a"｣;
is (do { class A30 { has $a = 1; method m { temp $a = 5; $!a } }; my $x = A30.new; $x.m }).raku,
    Q｢5｣;
is (do { class A31 { has Int $a = 1; method m { $a = "x"; CATCH { default { return .^name } } } }; A31.new.m }).raku,
    Q｢"X::TypeCheck::Assignment"｣;
is (do { class A32 { has $a = 1; has $f = { $a }; method m { $f() } }; A32.new.m }).raku,
    Q｢1｣;
is (do { class A33 { has $a = 1; method m { given 3 { $a += $_ }; $!a } }; A33.new.m }).raku,
    Q｢4｣;
is (do { class A34 { has $a = 1; class B34 { has $b = 2; method m { $b++; $!b } }; method m { B34.new.m ~ $a } }; A34.new.m }).raku,
    Q｢"31"｣;
is (do { class A35 { has $a = 1; method m { "x1y" ~~ /$a/; ~$/ } }; A35.new.m }).raku,
    Q｢"1"｣;
is (do { class A36 { has $a = 1; method m { if $a++ { $a++ }; while $a < 10 { $a++ }; $!a } }; A36.new.m }).raku,
    Q｢10｣;
is (do { class A37 { has $a = 1; method m(--> Int) { $a++; $!a }; method n(:$x = $a) { $x } }; my $x = A37.new; $x.m ~ $x.n }).raku,
    Q｢"22"｣;
is (do { class A38 { has $a = 1; method m { @(1,2).map({ $a += $_ }).sink; $!a } }; A38.new.m }).raku,
    Q｢4｣;
is (do { class A39 { has $a = 1; method m { [+] $a, $a } }; A39.new.m }).raku,
    Q｢2｣;
is (do { class A40 { has $a is rw = 1; method m { $a++; $!a } }; my $x = A40.new; $x.m }).raku,
    Q｢2｣;
is (do { class A41 { has $a = 1; method m { $a[0] = 5; $!a } }; try A41.new.m }).raku,
    Q｢5｣;
is (do { class A42 { has $a; method m { $a<k>++; $!a } }; A42.new.m }).raku,
    Q｢${:k(1)}｣;
is (do { class A43 { has $a = 1; method m { "x1y" ~~ /x$a/; ~$/ } }; A43.new.m }).raku,
    Q｢"x1"｣;
is (do { class A44 { has $a = "b"; method m { my $s = "abc"; $s ~~ s/$a/[$a]/; $s } }; A44.new.m }).raku,
    Q｢"a[b]c"｣;
is (do { class A45 { has $a = "b"; method m { my $s = "abc"; $s ~~ s{b} = $a ~ "z"; $s } }; A45.new.m }).raku,
    Q｢"abzc"｣;
is (do { class A46 { has $a = "b"; method m { my $s = "abc"; $s.subst(/b/, { $a ~ $/ }) } }; A46.new.m }).raku,
    Q｢"abbc"｣;
is (do { class A47 { has $a = "b"; method m { "abc" ~~ /b { $a = "seen" }/; $!a } }; A47.new.m }).raku,
    Q｢"seen"｣;
is (do { class A48 { has $a = "b"; method m { "abc" ~~ /(.) <?{ $0 eq $a }>/; ~$0 } }; A48.new.m }).raku,
    Q｢"b"｣;
is (do { class A49 { has @a = <b c>; method m { "abc" ~~ /@a/; ~$/ } }; A49.new.m }).raku,
    Q｢"b"｣;
is (do { class A50 { has $a = "b"; method m { "abc" ~~ /<$a>/; ~$/ } }; A50.new.m }).raku,
    Q｢"b"｣;
is (do { class A51 { has $a = "b"; method m { my $s = "abc"; $s ~~ tr/b/$a/; $s } }; A51.new.m }).raku,
    Q｢"a\$c"｣;
is (do { class A52 { has $a = 3; method m { "aaaa" ~~ /a ** {$a}/; ~$/ } }; A52.new.m }).raku,
    Q｢"aaa"｣;
is (do { class A53 { has $a = "b"; method m { my $s = "abb"; $s ~~ s:g/b/{$a++}/; $s ~ $!a } }; A53.new.m }).raku,
    Q｢"abcd"｣;
is (do { class A54 { has $a = "b"; method m { qq{$a.uc() {$a}} } }; A54.new.m }).raku,
    Q｢"B \{b}"｣;
is (do { class A55 { has $a = "b"; method m { my $s = "abc"; $s ~~ S/b/$a$a/ } }; A55.new.m }).raku,
    Q｢"abbc"｣;
is (do { class A56 { has $a = 5; method m { my $x = 1; s/1/7/ given $x; $x } }; A56.new.m }).raku,
    Q｢"7"｣;
is (do { class A57 { has $!a = 1; method m { s/1/7/ given $!a; $!a } }; A57.new.m }).raku,
    Q｢"7"｣;
is (do { class A58 { has $a = 1; method m { with $a { $_++ }; $!a } }; A58.new.m }).raku,
    Q｢2｣;
is (do { class A59 { has $a = 1; method m { for $a { $_++ }; $!a } }; A59.new.m }).raku,
    Q｢2｣;
is (do { class A60 { has $a = 1; method m { my $s = "k"; my %h = :$a, b => $a; %h.sort.gist } }; A60.new.m }).raku,
    Q｢"(a => 1 b => 1)"｣;
is (do { class A61 { has $a = 1; has @b; has %c; method m { @b.push: $a; %c<k> = $a; @b[0]++; $a++; "$!a @!b[] %!c<k>" } }; A61.new.m }).raku,
    Q｢"2 2 1"｣;
is (do { class A62 { has $a = 1; method m { if 5 -> $a { return $a } } }; A62.new.m }).raku,
    Q｢5｣;
is (do { class A63 { has $a = 1; method m { given 5 -> $a { $a } } }; A63.new.m }).raku,
    Q｢5｣;
is (do { class A64 { has $a = 1; method m(:$a = 4) { $a } }; A64.new.m }).raku,
    Q｢4｣;
is (do { class A65 { has $a = 1; method m([$a, $b]) { $a + $b } }; A65.new.m([2,3]) }).raku,
    Q｢5｣;
is (do { class A66 { has $a = 1; method m { sub f($a) { $a * 2 }; f(4) + $a } }; A66.new.m }).raku,
    Q｢9｣;
is (do { class A67 { has $a = 1; method m { my ($a, $b) = 5, 6; $a + $b + $!a } }; A67.new.m }).raku,
    Q｢12｣;
is (do { class A68 { has $a = 1; method m { try { my $a = 5; $a++ }; $a } }; A68.new.m }).raku,
    Q｢1｣;
is (do { class A69 { has $a = 1; my $z = 3; method m { $a + $z } }; A69.new.m }).raku,
    Q｢4｣;
is (do { class A70 { has $a = 1; submethod TWEAK(:$a) { $!a = $a * 2 }; method g { $a } }; A70.new(a => 4).g }).raku,
    Q｢8｣;
is (do { class A71 { has $a = 1; method m { start { $a++ }.result; $!a } }; A71.new.m }).raku,
    Q｢2｣;
is (do { class A72 { has $a = 1; method m { gather { take $a; $a = 3; take $a }.list } }; A72.new.m }).raku,
    Q｢(1, 3)｣;
is (do { class A73 { has $a; method m { ($a, $!a) = 1, 2; $a } }; A73.new.m }).raku,
    Q｢2｣;
is (do { class A74 { has $a = 1; method m { $a = 5; my $c = -> { $a }; $a = 6; $c() } }; A74.new.m }).raku,
    Q｢6｣;
is (do { class A75 { has $a = 1; method m { { $^a + 1 }(7) + $a } }; A75.new.m }).raku,
    Q｢9｣;
