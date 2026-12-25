use Test;

# `$obj.a[0] := $var` binds the element to the container of the variable, however
# the accessor is reached (#23886).
class C { has @.a; has %.h; has $.s is rw; has $.o is rw; method at($i) { @!a[$i] }; method hk($k) { %!h{$k} }; method m { @!a }; method f { @!a[0] = 0 }; method i { self } }
plan 29;

is (do { my @GOT; my $y = C.new(a => [1, 2]); my $bound = 5; $y.a[0] := $bound; $bound = 6; @GOT.push: ($y.at(0), $y.a[0]).gist; $y.f; @GOT.push: ($bound).gist; @GOT.join("|") }).raku,
    Q｢"(6 6)|0"｣;
is (do { my @GOT; my $y = C.new(h => {a=>1}); my $bound = 5; $y.h<a> := $bound; $bound = 6; @GOT.push: ($y.hk('a'), $y.h<a>).gist; $y.h<a> = 9; @GOT.push: ($bound).gist; @GOT.join("|") }).raku,
    Q｢"(6 6)|9"｣;
is (do { my @GOT; my $y = C.new(h => {a=>1}); my $bound = 5; $y.h<b> := $bound; $bound = 6; @GOT.push: ($y.hk('b')).gist;; @GOT.join("|") }).raku,
    Q｢"6"｣;
is (do { my @GOT; my $y = C.new(a => [1, 2]); my $bound = 5; $y.m[0] := $bound; $bound = 6; @GOT.push: ($y.at(0)).gist; @GOT.join("|") }).raku,
    Q｢"6"｣;
is (do { my @GOT; my $y = C.new(a => [1, 2]); my $bound = 5; $y.i.a[0] := $bound; $bound = 6; @GOT.push: ($y.at(0)).gist; @GOT.join("|") }).raku,
    Q｢"6"｣;
is (do { my @GOT; my $bound = 5; my @a = 1,2; sub g { @a }; g()[0] := $bound; $bound = 6; @GOT.push: (@a).gist; @GOT.join("|") }).raku,
    Q｢"[6 2]"｣;
is (do { my @GOT; my $y = C.new(a => [1, 2]); $y.a[0] := 5; try $y.a[0] = 6; @GOT.push: ($!.message).gist; @GOT.push: ($y.a).gist; @GOT.join("|") }).raku,
    Q｢"Cannot assign to an immutable value|[5 2]"｣;
is (do { my @GOT; my $y = C.new(a => [1, 2]); my @b = 1,2; $y.a[0] := @b; @b.push(3); @GOT.push: ($y.a).gist; @GOT.join("|") }).raku,
    Q｢"[[1 2 3] 2]"｣;
is (do { my @GOT; my $y = C.new(a => [1, 2]); my @b = 1,2; $y.a[0] := @b[1]; @b[1] = 7; @GOT.push: ($y.a).gist; @GOT.join("|") }).raku,
    Q｢"[7 2]"｣;
is (do { my @GOT; my $y = C.new(a => [[1, 2],3]); my $b = 5; $y.a[0][1] := $b; $b = 7; @GOT.push: ($y.a).gist; @GOT.join("|") }).raku,
    Q｢"[[1 7] 3]"｣;
is (do { my @GOT; my $y = C.new(h => {a=>{b=>1}}); my $b = 5; $y.h<a><b> := $b; $b = 7; @GOT.push: ($y.h).gist; @GOT.join("|") }).raku,
    Q｢"\{a => \{b => 7}}"｣;
is (do { my @GOT; my $y = C.new(s => [1,2]); my $b = 5; $y.s[0] := $b; $b = 7; @GOT.push: ($y.s).gist; @GOT.join("|") }).raku,
    Q｢"[7 2]"｣;
is (do { my @GOT; my $y = C.new(s => {a=>1}); my $b = 5; $y.s<a> := $b; $b = 7; @GOT.push: ($y.s).gist; @GOT.join("|") }).raku,
    Q｢"\{a => 7}"｣;
is (do { my @GOT; my $y = C.new(o => C.new(a=>[1])); my $b = 5; $y.o.a[0] := $b; $b = 7; @GOT.push: ($y.o.a).gist; @GOT.join("|") }).raku,
    Q｢"[7]"｣;
is (do { my @GOT; my $y = C.new(a => [1, 2]); my $b = 5; my $i = 1; $y.a[$i] := $b; $b = 7; @GOT.push: ($y.a).gist; @GOT.join("|") }).raku,
    Q｢"[1 7]"｣;
is (do { my @GOT; my $y = C.new(a => [1, 2]); my $b = 5; my $n = 'a'; $y."$n"()[0] := $b; $b = 7; @GOT.push: ($y.a).gist; @GOT.join("|") }).raku,
    Q｢"[7 2]"｣;
is (do { my @GOT; my @o = C.new(a => [1, 2]),; my $b = 5; @o[0].a[0] := $b; $b = 7; @GOT.push: (@o[0].a).gist; @GOT.join("|") }).raku,
    Q｢"[7 2]"｣;
is (do { my @GOT; my $y = C.new(a => [1, 2]); my $b = 5; my $r = ($y.a[0] := $b); $b = 8; @GOT.push: ($r).gist; @GOT.join("|") }).raku,
    Q｢"5"｣;
is (do { my @GOT; my $y = C.new(a => [1, 2]); my $b = 5; for ^1 { $y.a[$_] := $b }; $b = 8; @GOT.push: ($y.a).gist; @GOT.join("|") }).raku,
    Q｢"[8 2]"｣;
is (do { my @GOT; my $y = C.new(a => [1, 2]); my $b = 5; my $f = { $y.a[0] := $b }; $f(); $b = 8; @GOT.push: ($y.a).gist; @GOT.join("|") }).raku,
    Q｢"[8 2]"｣;
is (do { my @GOT; my $y = C.new(a => [1, 2]); sub q($v is rw) { $y.a[0] := $v }; my $b = 5; q($b); $b = 8; @GOT.push: ($y.a).gist; @GOT.join("|") }).raku,
    Q｢"[8 2]"｣;
is (do { my @GOT; my $b = 5; my $p = (a => [1,2]); $p.value[0] := $b; $b = 8; @GOT.push: ($p).gist; @GOT.join("|") }).raku,
    Q｢"a => [8 2]"｣;
is (do { my @GOT; my $y = C.new; my $b = 5; $y.s<a> := $b; $b = 7; @GOT.push: ($y.s).gist; @GOT.join("|") }).raku,
    Q｢"\{a => 7}"｣;
is (do { my @GOT; my $y = C.new; my $b = 5; $y.a[3] := $b; $b = 7; @GOT.push: ($y.a).gist; @GOT.join("|") }).raku,
    Q｢"[(Any) (Any) (Any) 7]"｣;
is (do { my @GOT; class T29 { method g(\r) { r } }; my @r=1,2; my $b=5; T29.g(@r)[0] := $b; $b=6; @GOT.push: (@r).gist; @GOT.join("|") }).raku,
    Q｢"[6 2]"｣;
is (do { my @GOT; my $y = C.new(a => [1, 2]); my $b = 5; $y.a.[0] := $b; $b = 7; @GOT.push: ($y.a).gist; @GOT.join("|") }).raku,
    Q｢"[7 2]"｣;
is (do { my @GOT; my $y = C.new(a => [1, 2]); my $b = 5; $y.a[2-1] := $b; $b = 7; @GOT.push: ($y.a).gist; @GOT.join("|") }).raku,
    Q｢"[1 7]"｣;
is (do { my @GOT; my $y = C.new(h => {}); my $b = 5; my $k='z'; $y.h{$k} := $b; $b = 7; @GOT.push: ($y.h).gist; @GOT.join("|") }).raku,
    Q｢"\{z => 7}"｣;
is (do { my @GOT; my $y = C.new(h => {}); my $b = 5; $y.h{1} := $b; $b = 7; @GOT.push: ($y.h).gist; @GOT.join("|") }).raku,
    Q｢"\{1 => 7}"｣;
