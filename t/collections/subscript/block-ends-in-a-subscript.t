use Test;

# A block that ends in a subscript hands back the container of the element, also
# of a variable that is itself the one item (#24232).
plan 117;

# The value of `c`, or the name of the exception it throws.
sub e(&c) { my $r = try c(); $! ?? $!.^name !! $r }

is (e({ my @o; my @a = 1,2; for @a.map({ $_[0] }) { $_++ }; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[2 3]"｣;
is (e({ my @o; my $x = 5; my &f = { $_[0] }; f($x) = 6; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"6"｣;
is (e({ my @o; my @a = 1,2; @a.map({ $_[0] })[0] = 9; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[9 2]"｣;
is (e({ my @o; my @a = [1,2],; for @a.map({ $_[0] }) { $_++ }; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[[2 2]]"｣;
is (e({ my @o; my @a = 1,2; for @a.map(-> \r { r[0] }) { $_++ }; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[2 3]"｣;
is (e({ my @o; my @a = 1,2; for @a.map(-> $r is rw { $r[0] }) { $_++ }; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[2 3]"｣;
is (e({ my @o; my $x = 5; sub f(\r) is rw { r[0] }; f($x) = 6; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"6"｣;
is (e({ my @o; my $x = 5; sub f() is rw { $x[0] }; f() = 6; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"6"｣;
is (e({ my @o; my $x = 5; my \c := $x[0]; c = 6; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"6"｣;
is (e({ my @o; my $x = 5; my $c := $x[0]; $c = 6; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"6"｣;
is (e({ my @o; my $x = 5; for $x[0] { $_ = 6 }; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"6"｣;
is (e({ my @o; my $x = 5; given $x[0] { $_ = 6 }; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"6"｣;
is (e({ my @o; my $x = 5; sub f($a is rw) { $a = 6 }; f($x[0]); @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"6"｣;
is (e({ my @o; my %h = a=>1; for %h.values.map({ $_[0] }) { $_++ }; @o.push((%h).gist); @o.join("|") })).raku,
    Q｢"\{a => 2}"｣;
is (e({ my @o; my $x = 5; my &f = { $_[0][0] }; f($x) = 6; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"6"｣;
is (e({ my @o; my $x = 5; my &f = { $_[*-1] }; f($x) = 6; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"6"｣;
is (e({ my @o; my $x = 5; my &f = { $_[1] }; f($x) = 6; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"X::OutOfRange"｣;
is (e({ my @o; my $x = 5; my &f = { my $i = 0; $_[$i] }; f($x) = 6; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"6"｣;
is (e({ my @o; my $x = {a=>1}; my &f = { $_[0] }; f($x) = 6; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"6"｣;
is (e({ my @o; my $x; my &f = { $_[0] }; f($x) = 6; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"[6]"｣;
is (e({ my @o; my &f = { $_[0] }; @o.push((f(5).VAR.^name).gist); f(5) = 6; @o.join("|") })).raku,
    Q｢"X::Assignment::RO"｣;
is (e({ my @o; my $x = 5; my &f = { $_[0] }; @o.push((f($x).VAR.^name).gist); @o.push((f($x)++).gist); @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"Scalar|5|6"｣;
is (e({ my @o; my @a = 1,2; @o.push((@a.map({ $_[0] }), @a.map({ $_[0] })[0].VAR.^name).gist); @o.join("|") })).raku,
    Q｢"((1 2) Scalar)"｣;
is (e({ my @o; my $x = 5; my &f = { $_[0,] }; @o.push((f($x).raku).gist); f($x)[0] = 6; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"(5,)|6"｣;
is (e({ my @o; my $x = 5; my &f = { $_[*] }; @o.push((f($x).raku).gist); f($x)[0] = 6; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"X::Assignment::RO"｣;
is (e({ my @o; my $x = 5; my &f = { $_[0,0] }; @o.push((f($x).raku).gist); f($x)[1] = 6; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"(5, 5)|6"｣;
is (e({ my @o; my $x = 5; my &f = { @$_[0] }; f($x) = 6; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"X::Assignment::RO"｣;
is (e({ my @o; my $x = 5; my &f = { $_.[0] }; f($x) = 6; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"6"｣;
is (e({ my @o; my $x = 5; my &f = { .[0] }; f($x) = 6; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"6"｣;
is (e({ my @o; my $x = 5; my &f = -> $y { $y[0] }; f($x) = 6; @o.push(($x).gist); CATCH { default { @o.push((.^name, $x).gist) } }; @o.join("|") })).raku,
    Q｢Any｣;
is (e({ my @o; my $x = 5; my @b := ($x[0],); @b[0] = 6; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"6"｣;
is (e({ my @o; my $x = 5; my &f = { ($_[0],) }; f($x)[0] = 6; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"6"｣;
is (e({ my @o; my $x = 5; my &f = { $_[0] // 3 }; f($x) = 6; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"6"｣;
is (e({ my @o; my $x = 5; my $p = (a => $x[0]); $p.value = 6; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"6"｣;
is (e({ my @o; my $x = 5; my @a; @a[0] := $x[0]; @a[0] = 6; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"6"｣;
is (e({ my @o; my @a = 1,2; my @b := @a.map({ $_[0] }).list; $_++ for @b; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[2 3]"｣;
is (e({ my @o; my @a = 1,2; @o.push((@a.sort({ $_[0] }), @a.grep({ $_[0] == 1 })).gist); @o.join("|") })).raku,
    Q｢"((1 2) (1))"｣;
is (e({ my @o; my @a = 1,2; for @a { for $_[0] { $_++ } }; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[2 3]"｣;
is (e({ my @o; my @a = 1,2; $_++ for @a.map({ $_[0] if True }); @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[2 3]"｣;
is (e({ my @o; my @a = 1,2,3; my &f = { @a[0,1] }; f()[0] = 9; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[9 2 3]"｣;
is (e({ my @o; my @a = 1,2,3; my &f = { @a[*-1] }; f() = 9; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[1 2 9]"｣;
is (e({ my @o; my @a = 1,2,3; my &f = { @a[^2] }; f()[1] = 9; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[1 9 3]"｣;
is (e({ my @o; my %h = a => 1; my &f = { %h<a b> }; f()[1] = 9; @o.push((%h).gist); @o.join("|") })).raku,
    Q｢"\{a => 1, b => 9}"｣;
is (e({ my @o; my @a = 1,2,3; my &f = { @a[*] }; f()[1] = 9; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[1 9 3]"｣;
is (e({ my @o; my @a = 1,2,3; my &f = { @a[5] }; f() = 9; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[1 2 3 (Any) (Any) 9]"｣;
is (e({ my @o; my @a = 1,2,3; my &f = { @a[*-5] }; @o.push((f().^name).gist); @o.join("|") })).raku,
    Q｢"Failure"｣;
is (e({ my @o; my @a = 1,2,3; my &f = { @a[*-5] }; my $r = try { f(); 1 }; @o.push(($r).gist); @o.join("|") })).raku,
    Q｢"(Any)"｣;
is (e({ my @o; my @a = 1,2,3; my &f = { @a[1..*] }; f()[0] = 9; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[1 9 3]"｣;
is (e({ my @o; my @a = 1,2,3; my &f = { @a[-> $n { 0 }] }; f() = 9; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[9 2 3]"｣;
is (e({ my @o; my @a = 1,2,3; my $i = 1; my &f = { @a[$i + 1] }; f() = 9; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[1 2 9]"｣;
is (e({ my @o; my @a = 1,2,3; my $i = 1; my &f = { @a[$i, 2] }; $_++ for f(); @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[1 3 4]"｣;
is (e({ my @o; my @a = [1,2],[3,4]; my &f = { @a[1][0] }; f() = 9; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[[1 2] [9 4]]"｣;
is (e({ my @o; my @a = [1,2],[3,4]; my &f = { @a[1][*-1] }; f() = 9; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[[1 2] [3 9]]"｣;
is (e({ my @o; my @a = 1,2,3; my &f = { @a[0,1] }; my @b = f(); @b[0] = 7; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[1 2 3]"｣;
is (e({ my @o; my @a = 1,2,3; my &f = { @a[0,1] }; my $l = f(); @a[0] = 7; @o.push(($l).gist); @o.join("|") })).raku,
    Q｢"(7 2)"｣;
is (e({ my @o; my @a = 1,2,3; @o.push(((^2).map({ @a[$_, $_ + 1] }).raku).gist); @o.join("|") })).raku,
    Q｢"((1, 2), (2, 3)).Seq"｣;
is (e({ my @o; my @a = 1,2,3; for (^2).map({ @a[$_ + 1] }) { $_++ }; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[1 3 4]"｣;
is (e({ my @o; my @a = 1,2,3; for (0,1).map({ @a[$_ .. 1] }) { .[0]++ }; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[2 3 3]"｣;
is (e({ my @o; my %h = a => 1, b => 2; my &f = { %h{"a" ~ ""} }; f() = 9; @o.push((%h).gist); @o.join("|") })).raku,
    Q｢"\{a => 9, b => 2}"｣;
is (e({ my @o; my %h = a => 1, b => 2; my &f = { %h{*} }; $_ = 5 for f(); @o.push((%h).gist); @o.join("|") })).raku,
    Q｢"\{a => 5, b => 5}"｣;
is (e({ my @o; my %h = a => 1; my &f = { %h{"z" ~ ""} }; f(); @o.push((%h).gist); @o.join("|") })).raku,
    Q｢"\{a => 1}"｣;
is (e({ my @o; my %h = a => 1; my &f = { %h<a z> }; f(); @o.push((%h).gist); @o.push((f().raku).gist); @o.join("|") })).raku,
    Q｢"\{a => 1}|(1, Any)"｣;
is (e({ my @o; my @a = 1,2,3; my &f = { @a[7,8] }; @o.push((f().raku).gist); @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"(Any, Any)|[1 2 3]"｣;
is (e({ my @o; my $l = (1,2,3); my &f = { $l[0,1] }; try { f()[0] = 9 }; @o.push(($!.message).gist); @o.join("|") })).raku,
    Q｢"Cannot modify an immutable List ((1 2))"｣;
is (e({ my @o; my $l = (1,2,3); my &f = { $l[*-1] }; try { f() = 9 }; @o.push(($!.message).gist); @o.join("|") })).raku,
    Q｢"Cannot modify an immutable Int (3)"｣;
is (e({ my @o; my &f = { (1,2,3)[1 .. 2] }; @o.push((f().raku).gist); @o.join("|") })).raku,
    Q｢"(2, 3)"｣;
is (e({ my @o; my &f = { (1,2,3)[*-7] }; try { @o.push((f()).gist) }; @o.push(($!.message).gist); @o.join("|") })).raku,
    Q｢"Effective index out of range. Is: -4, should be in 0..^Inf"｣;
is (e({ my @o; my int @a = 1,2,3; my &f = { @a[0,1] }; @o.push((f().raku).gist); @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"(1, 2)|[1 2 3]"｣;
is (e({ my @o; my @a[3] = 1,2,3; my &f = { @a[0,1] }; @o.push((f().raku).gist); @o.join("|") })).raku,
    Q｢"(1, 2)"｣;
is (e({ my @o; my $s = "abc"; my &f = { $s[0] }; f() = "z"; @o.push(($s).gist); @o.join("|") })).raku,
    Q｢"z"｣;
is (e({ my @o; my @a = 1,2,3; my &f = -> $i { @a[$i .. 2] }; f(1)[0] = 9; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[1 9 3]"｣;
is (e({ my @o; my @a = 1,2,3; my &f = { @a[()] }; @o.push((f().raku).gist); @o.join("|") })).raku,
    Q｢"()"｣;
is (e({ my @o; my @a = 1,2,3; my &f = { @a[0,1] }; @o.push((f().^name, f().elems).gist); @o.push((f()[0].VAR.^name).gist); @o.join("|") })).raku,
    Q｢"(List 2)|Scalar"｣;
is (e({ my @o; my @a = ^4; my @i = 1,2; my &f = { @a[@i] }; f()[1] = 9; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[0 1 9 3]"｣;
is (e({ my @o; my @a = ^4; my $b = (^2).map({ @a[$_,2] }).List; @a[0] = 7; @o.push(($b).gist); @o.join("|") })).raku,
    Q｢"((7 2) (1 2))"｣;
is (e({ my @o; my %h{Int} = 1 => 2; my &f = { %h{1,3} }; @o.push((f().raku).gist); @o.push((%h).gist); @o.join("|") })).raku,
    Q｢"(2, Any)|\{1 => 2}"｣;
is (e({ my @o; my $m = "ab" ~~ /(.)(.)/; my &f = { $m[0,1] }; @o.push((f().raku.chars > 5).gist); my &g = { $m[*-1] }; @o.push((g().Str).gist); @o.join("|") })).raku,
    Q｢"True|b"｣;
is (e({ my @o; my @a = 1,2,3; @o.push((@a.map({ @a[*-1] }).raku).gist); @o.push((@a.sort({ @a[*-$_] }).raku).gist); @o.join("|") })).raku,
    Q｢"(3, 3, 3).Seq|(3, 2, 1).Seq"｣;
is (e({ my @o; my @a = 3,1,2; @o.push((@a.sort({ $^a <=> $^b }).raku).gist); @o.push((("b1","a2").sort({ .comb[1] }).raku).gist); @o.push((("b1","a2").sort({ .comb[0,1] }).raku).gist); @o.join("|") })).raku,
    Q｢"(1, 2, 3).Seq|(\"b1\", \"a2\").Seq|(\"a2\", \"b1\").Seq"｣;
is (e({ my @o; my @l = ("x",3),("y",1); @o.push((@l.sort({ $_[1] }).raku).gist); @o.push((@l.sort(*[1]).raku).gist); @o.push((@l.map({ $_[0,1] }).raku).gist); @o.push((@l.first({ $_[1] == 1 }).raku).gist); @o.push((@l.classify({ $_[0] }).raku).gist); @o.join("|") })).raku,
    Q｢"(\$(\"y\", 1), \$(\"x\", 3)).Seq|(\$(\"y\", 1), \$(\"x\", 3)).Seq|((\"x\", 3), (\"y\", 1)).Seq|\$(\"y\", 1)|(my Mu \%\{Mu} = :x(\$[(\"x\", 3),]), :y(\$[(\"y\", 1),]))"｣;
is (e({ my @o; my $x = 5; sub g is rw { $x[0] }; g() = 4; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"4"｣;
is (e({ my @o; my $x = 5; my $y := $x[*-1]; $y = 3; @o.push(($x).gist); my $z := $x[*]; @o.push(($z.raku).gist); @o.join("|") })).raku,
    Q｢"3|(3,)"｣;
is (e({ my @o; my %h; my &f = { %h<a><b> }; f() = 1; @o.push((%h).gist); @o.join("|") })).raku,
    Q｢"\{a => \{b => 1}}"｣;
is (e({ my @o; my %h; my &f = { %h<a><b> }; f(); @o.push((%h).gist); @o.join("|") })).raku,
    Q｢"\{}"｣;
is (e({ my @o; my @a; my &f = { @a[1][0] }; f() = 1; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[(Any) [1]]"｣;
is (e({ my @o; my @a; my &f = { @a[1][0] }; f(); @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[]"｣;
is (e({ my @o; my $x; my &f = { $x[1][0] }; f() = 1; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"[(Any) [1]]"｣;
is (e({ my @o; my $x; my &f = { $x<a><b> }; f(); @o.push(($x.raku).gist); @o.join("|") })).raku,
    Q｢"Any"｣;
is (e({ my @o; my $x; my &f = { $x<a><b> }; f() = 3; @o.push(($x.raku).gist); @o.join("|") })).raku,
    Q｢"\$\{:a(\$\{:b(3)})}"｣;
is (e({ my @o; my %h = a => 5; my &f = { %h<a>[0] }; f() = 1; @o.push((%h).gist); @o.join("|") })).raku,
    Q｢"\{a => 1}"｣;
is (e({ my @o; my %h = a => 5; my &f = { %h<a>[0][0] }; f() = 1; @o.push((%h).gist); @o.join("|") })).raku,
    Q｢"\{a => 1}"｣;
is (e({ my @o; my @a = 5,6; my &f = { @a[1][0] }; f() = 1; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[5 1]"｣;
is (e({ my @o; my @a = 5,6; my &f = { $_[0] }; f(@a[1]) = 1; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[5 1]"｣;
is (e({ my @o; my @a = [1,[2,3]],; my &f = { @a[0][1][0] }; f() = 1; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[[1 [1 3]]]"｣;
is (e({ my @o; my @a = [1,[2,3]],; my &f = { @a[0][1][0,1] }; f()[1] = 1; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[[1 [2 1]]]"｣;
is (e({ my @o; my @a = {a => 1},; my &f = { @a[0]<a> }; f() = 7; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[\{a => 7}]"｣;
is (e({ my @o; my $l = ((1,2),(3,4)); my &f = { $l[1][0] }; try { f() = 7 }; @o.push(($!.message).gist); @o.join("|") })).raku,
    Q｢"Cannot modify an immutable Int (3)"｣;
is (e({ my @o; my $x = 5; my &f = { $x[0][0] }; f() = 7; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"7"｣;
is (e({ my @o; my $x; my &f = { $_<a> }; f($x) = 7; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"\{a => 7}"｣;
is (e({ my @o; my $x; my &f = { $_<a> }; f($x); @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"(Any)"｣;
is (e({ my @o; my $x; my &f = { $_<a><b> }; f($x) = 1; @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"\{a => \{b => 1}}"｣;
is (e({ my @o; my @a; my &f = { $_[2] }; f(@a) = 1; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[(Any) (Any) 1]"｣;
is (e({ my @o; my &f = { $_[0] }; try { f(Int) = 1 }; @o.push(($!.^name).gist); @o.join("|") })).raku,
    Q｢"X::Assignment::RO"｣;
is (e({ my @o; my @a; @a[2] = 1; for @a { $_[0] //= 3 }; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[[3] [3] 1]"｣;
is (e({ my @o; my @a = Any, 2; @o.push((@a.map({ $_[0] }).raku).gist); @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"(Any, 2).Seq|[(Any) 2]"｣;
is (e({ my @o; my @a = Any, 2; for @a.map({ $_[0] }) { $_ = 4 }; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[[4] 4]"｣;
is (e({ my @o; my $x = 5; my &f = { $x[0]<a> }; try { f() = 7 }; @o.push(($!.^name).gist); @o.push(($x).gist); @o.join("|") })).raku,
    Q｢"X::AdHoc|5"｣;
is (e({ my @o; my @a = 1,2; my &f = { @a[0,1][0] }; f() = 7; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[7 2]"｣;
is (e({ my @o; my @a = 1,2; my &f = { @a[*-1][0] }; f() = 7; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[1 7]"｣;
is (e({ my @o; my &f = { Failure.new("boo") }; try { f() = 7 }; @o.push(($!.message).gist); @o.join("|") })).raku,
    Q｢"boo"｣;
is (e({ my @o; sub g is rw { fail "boo" }; try { g() = 7 }; @o.push(($!.message).gist); @o.join("|") })).raku,
    Q｢"boo"｣;
is (e({ my @o; my %h = a => 1; my $s := %h<a b>; $s[1] = 9; @o.push((%h).gist); @o.join("|") })).raku,
    Q｢"\{a => 1, b => 9}"｣;
is (e({ my @o; my $l = (1,2,3); my $s := $l[0,1]; try { $s[0] = 9 }; @o.push(($!.message).gist); @o.push(($s).gist); @o.join("|") })).raku,
    Q｢"Cannot modify an immutable List ((1 2))|(1 2)"｣;
is (e({ my @o; my $l = (1,2,3); my $s := $l[0,1]; @o.push(($s[0].VAR.^name).gist); @o.join("|") })).raku,
    Q｢"Int"｣;
is (e({ my @o; my %h = a => 1; my $s := %h<a b>; @o.push((%h).gist); @o.push(($s.raku).gist); @o.push(($s[1].VAR.^name).gist); @o.join("|") })).raku,
    Q｢"\{a => 1}|(1, Any)|Scalar"｣;
is (e({ my @o; my %h = a => 1; for %h<a b> { $_ = 3 }; @o.push((%h).gist); @o.join("|") })).raku,
    Q｢"\{a => 3, b => 3}"｣;
is (e({ my @o; my %h = a => 1; sub f(\r) { r[1] = 3 }; f(%h<a b>); @o.push((%h).gist); @o.join("|") })).raku,
    Q｢"\{a => 1, b => 3}"｣;
