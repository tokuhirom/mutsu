use Test;

# A read-only parameter takes the value of a slipped element, not its container.
# https://github.com/tokuhirom/mutsu/issues/24082
plan 12;

is (do { my @o; my $v = 5; my @a; @a[0] := $v; sub s($x) { $v = $v + 1; $x }; @o.push: (s(|@a)).gist; $v = 5; @o.push: (s(@a[0])).gist;; @o.join("|") }).raku,
    Q｢"5|5"｣;
is (do { my @o; my $v = 5; my @a; @a[0] := $v; my &f = -> $x { $v = $v + 1; $x }; @o.push: (&f(|@a)).gist; @o.push: (f(|@a)).gist;; @o.join("|") }).raku,
    Q｢"5|6"｣;
is (do { my @o; my $v = 5; my @a; @a[0] := $v; sub s($x is rw) { $x = 9 }; s(|@a); @o.push: ($v, @a).gist;; @o.join("|") }).raku,
    Q｢"(9 [9])"｣;
is (do { my @o; my $v = 5; my @a; @a[0] := $v; sub s(\x) { x = 9 }; s(|@a); @o.push: ($v, @a).gist; my @b = 1,2; sub s2(\x, $y is rw) { x = 3; $y = 4 }; s2(|@b); @o.push: (@b).gist;; @o.join("|") }).raku,
    Q｢"(9 [9])|[3 4]"｣;
is (do { my @o; my $v = 5; my @a; @a[0] := $v; multi s(Int $x) { $v = $v + 1; $x }; multi s(Str $x) { 0 }; @o.push: (s(|@a)).gist;; @o.join("|") }).raku,
    Q｢"5"｣;
is (do { my @o; my $v = 5; my @a; @a[0] := $v; class S1 { method m($x) { $v = $v + 1; $x } }; @o.push: (S1.m(|@a)).gist; @o.push: (S1.new.m(|@a)).gist;; @o.join("|") }).raku,
    Q｢"5|6"｣;
is (do { my @o; my $v = 5; my %h; %h<x> := $v; sub s(:$x) { $v = $v + 1; $x }; @o.push: (s(|%h)).gist; class S2 { method m(:$x) { $v = $v + 1; $x } }; @o.push: (S2.m(|%h)).gist;; @o.join("|") }).raku,
    Q｢"5|6"｣;
is (do { my @o; my $v = 5; my @a; @a[0] := $v; sub s(*@x) { $v = $v + 1; @x[0] }; @o.push: (s(|@a)).gist; sub s2(*@x) { @x[0] = 1 }; s2(|@a); @o.push: ($v).gist;; @o.join("|") }).raku,
    Q｢"5|6"｣;
is (do { my @o; my $v = 5; my @a; @a[0] := $v; sub s($x is copy) { $v = $v + 1; $x++; $x }; @o.push: (s(|@a), $v).gist; sub o($x = 1) { $v = $v + 1; $x }; @o.push: (o(|@a), $v).gist;; @o.join("|") }).raku,
    Q｢"(6 6)|(6 7)"｣;
is (do { my @o; my $v = 5; sub s($x) { $v = $v + 1; $x }; my $c = \($v); @o.push: (s(|$c)).gist; my $l = ($v,); @o.push: (s(|$l)).gist; @o.push: (s(|($v,))).gist;; @o.join("|") }).raku,
    Q｢"5|6|7"｣;
is (do { my @o; my $v = 5; my @a; @a[0] := $v; sub s(Int $x) { my &c = { $x }; $v = 8; c() }; @o.push: (s(|@a)).gist; sub r($x) { my \y := $x; $v = 3; y }; @o.push: (r(|@a)).gist;; @o.join("|") }).raku,
    Q｢"5|8"｣;
is (do { my @o; my $v = [1]; my @a; @a[0] := $v; sub s($x) { $v.push(2); $x }; @o.push: (s(|@a)).gist; sub s2($x) { $v = 3; $x }; @o.push: (s2(|@a)).gist;; @o.join("|") }).raku,
    Q｢"[1 2]|[1 2]"｣;
