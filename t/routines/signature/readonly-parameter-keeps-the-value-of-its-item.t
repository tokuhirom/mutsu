use Test;

# A read-only `$x` of `for`, `.map`, `.grep` and `.first` holds the value its
# item had when the iteration began, not the item's container.

plan 67;

# The value of `c`, or the name of the exception it throws.
sub e(&c) { my $r = try c(); $! ?? $!.^name !! $r }

is (e({ my @o; my $v = 5; my @a; @a[0] := $v; for @a -> $x { $v++; @o.push(($x).gist) }; @o.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @o; my $v = 5; my @a; @a[0] := $v; @o.push((@a.map(-> $x { $v++; $x }).join).gist); @o.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @o; my $v = 5; my @a; @a[0] := $v; @o.push((@a.map(-> Int $x { $v++; $x }).join).gist); @o.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @o; my $v = 5; my @a; @a[0] := $v; @o.push((@a.first(-> $x { $v++; $x == 5 })).gist); @o.join("|") })).raku,
    Q｢"6"｣;
is (e({ my @o; my $v = 5; my @a; @a[0] := $v; @o.push((@a.grep(-> $x { $v++; $x == 5 }).join).gist); @o.join("|") })).raku,
    Q｢"6"｣;
is (e({ my @o; my @m = 1,2; for @m -> $x { @m[0] = 9; @o.push(($x).gist) }; @o.join("|") })).raku,
    Q｢"1|2"｣;
is (e({ my @o; my @m = 1,2; for @m -> $x, $y { @m[0] = 9; @o.push(($x).gist) }; @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; my @m = 1,2; @o.push((@m.map(-> $x, $y { @m[0] = 9; $x + $y }).join).gist); @o.join("|") })).raku,
    Q｢"3"｣;
is (e({ my @o; my @m = 1,2; @o.push((@m.first(-> $x { @m[0] = 9; $x == 1 })).gist); @o.join("|") })).raku,
    Q｢"9"｣;
is (e({ my @o; my %h = a=>1; for %h.values -> $x { %h<a> = 2; @o.push(($x).gist) }; @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; my %h = a=>1; for %h.kv -> $k, $x { %h<a> = 2; @o.push(($x).gist) }; @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; my %h = a=>1; @o.push((%h.values.map(-> $x { %h<a> = 2; $x }).join).gist); @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; my @m = 1,2; my @c; for @m -> $x { @c.push({ $x }) }; @m[0] = 7; @o.push((@c[0]()).gist); @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; my @m = 1,2; my @c = @m.map(-> $x { { $x } }); @m[0] = 7; @o.push((@c[0]).gist); @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; my @m = 1,2; my @c; @m.map(-> $x { @c.push(sub { $x }) }).eager; @m[0] = 7; @o.push((@c[0]()).gist); @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; my $v = 5; my @a; @a[0] := $v; for @a -> Int $x { $v++; @o.push(($x).gist) }; @o.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @o; my $v = 5; for $v -> $x { $v++; @o.push(($x).gist) }; @o.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @o; my $v = 5; for $v, 3 -> $x { $v++; @o.push(($x).gist) }; @o.join("|") })).raku,
    Q｢"5|3"｣;
is (e({ my @o; my $v = 5; @o.push((($v, 3).map(-> $x { $v++; $x }).join("|")).gist); @o.join("|") })).raku,
    Q｢"5|3"｣;
is (e({ my @o; my $v = 5; given $v -> $x { $v++; @o.push(($x).gist) }; @o.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @o; my $v = 5; if $v -> $x { $v++; @o.push(($x).gist) }; @o.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @o; my $v = 5; with $v -> $x { $v++; @o.push(($x).gist) }; @o.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @o; my $v = 5; sub f($x) { $v++; $x }; @o.push((f($v)).gist); @o.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @o; my $v = 5; my &f = -> $x { $v++; $x }; @o.push((f($v)).gist); @o.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @o; my @m = 1,2; my &f = -> $x { @m[0]++; $x }; @o.push((f(@m[0])).gist); @o.push((@m.map(&f).join).gist); @o.join("|") })).raku,
    Q｢"1|22"｣;
is (e({ my @o; my @m = 1,2; @o.push((@m.sort(-> $x { @m[1] = 0; $x }).join).gist); @o.join("|") })).raku,
    Q｢"12"｣;
is (e({ my @o; my @m = 2,1; @o.push((@m.max(-> $x { @m[0] = 0; $x })).gist); @o.join("|") })).raku,
    Q｢"2"｣;
is (e({ my @o; my @m = 1,2; @o.push((@m.classify(-> $x { @m[0] = 5; $x }).keys.sort.join).gist); @o.join("|") })).raku,
    Q｢"12"｣;
is (e({ my @o; my @m = 1,2; @o.push((@m.reduce(-> $a, $b { @m[0] = 5; $a + $b })).gist); @o.join("|") })).raku,
    Q｢"3"｣;
is (e({ my @o; my @m = 1,2; for @m <-> $x { @m[0] = 9; @o.push(($x).gist) }; @o.join("|") })).raku,
    Q｢"9|2"｣;
is (e({ my @o; my @m = 1,2; for @m -> $x is copy { @m[0] = 9; @o.push(($x).gist) }; @o.join("|") })).raku,
    Q｢"1|2"｣;
is (e({ my @o; my @m = 1,2; for @m -> $x is raw { @m[0] = 9; @o.push(($x).gist) }; @o.join("|") })).raku,
    Q｢"9|2"｣;
is (e({ my @o; my @m = 1,2; for @m -> \x { @m[0] = 9; @o.push((x).gist) }; @o.join("|") })).raku,
    Q｢"9|2"｣;
is (e({ my @o; my @m = 1,2; for @m.kv -> $i, $x { @m[0] = 9; @o.push(($x).gist) }; @o.join("|") })).raku,
    Q｢"1|2"｣;
is (e({ my @o; my @m = 1,2; for @m Z @m -> ($x, $y) { @m[0] = 9; @o.push(($x).gist) }; @o.join("|") })).raku,
    Q｢"1|2"｣;
is (e({ my @o; my @m = [1],[2]; for @m -> $x { @m[0] = 9; @o.push(($x).gist) }; @o.join("|") })).raku,
    Q｢"[1]|[2]"｣;
is (e({ my @o; my @m = 1,2; my $s = ''; for @m -> $x { @m[1] = 9; $s ~= $x }; @o.push(($s).gist); @o.join("|") })).raku,
    Q｢"19"｣;
is (e({ my @o; my @m = 1,2; @o.push((@m.first({ @m[0] = 9; $_ == 1 })).gist); @o.join("|") })).raku,
    Q｢"Nil"｣;
is (e({ my @o; my @m = 1,2; @o.push((@m.first(-> $x { @m[0] = 9; True })).gist); @o.join("|") })).raku,
    Q｢"9"｣;
is (e({ my @o; my $v = 5; my $w := $v; for $w -> $x { $v = 1; @o.push(($x).gist) }; @o.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @o; my @m = 1,2; @o.push((@m.deepmap(-> $x { @m[0] = 9; $x }).join("|")).gist); @o.join("|") })).raku,
    Q｢"1|2"｣;
is (e({ my @o; my @a = [1,2],; for @a -> $x is raw { @o.push(([$x].elems).gist) }; @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; for ((1,2),3) -> $x is raw { @o.push(([$x].elems).gist) }; @o.join("|") })).raku,
    Q｢"2|1"｣;
is (e({ my @o; my $v = 5; my @a; @a[0] := $v; sub f($x) { $v++; $x }; @o.push((f(@a[0])).gist); @o.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @o; my $v = 5; my @a; @a[0] := $v; sub f(*@x) { my &g = -> $x { $v++; $x }; g(@x[0]) }; @o.push((f(|@a)).gist); @o.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @o; my $v = 5; my @a; @a[0] := $v; class C53 { method m($x) { $v++; $x } }; @o.push((C53.m(@a[0])).gist); @o.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @o; my $v = 5; my @a; @a[0] := $v; class D54 { has $.x }; my $d = D54.new(x => @a[0]); $v++; @o.push(($d.x).gist); @o.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @o; my $b = <a a>.BagHash; for $b.pairs -> $x { $x.value = 7 }; @o.push(($b<a>).gist); @o.join("|") })).raku,
    Q｢"7"｣;
is (e({ my @o; my $s = "abc"; my @a; @a[0] := $s; for @a -> $x { $s = "d"; @o.push(($x ~~ /b/).gist) }; @o.join("|") })).raku,
    Q｢"｢b｣"｣;
is (e({ my @o; my $v = [1]; my @a; @a[0] := $v; for @a -> $x { $x.push(2); $v = 3; @o.push(($x).gist) }; @o.push(($v).gist); @o.join("|") })).raku,
    Q｢"[1 2]|3"｣;
is (e({ my @o; my int @a = 1,2; for @a -> $x { @a[0] = 9; @o.push(($x).gist) }; @o.join("|") })).raku,
    Q｢"1|2"｣;
is (e({ my @o; my $v = 5; my @c; my @a; @a[0] := $v; for @a -> $x { @c.push(-> { $x }) }; $v = 1; @o.push((@c[0]()).gist); @o.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @o; my $p := Proxy.new(FETCH => { 3 }, STORE => -> $, $n { @o.push(($n).gist) }); for ($p,) -> $x { @o.push(($x).gist) }; @o.join("|") })).raku,
    Q｢"3"｣;
is (e({ my @o; my $v = 5; for ($v, 1) -> $x, $y { $v++; @o.push(($x).gist) }; @o.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @o; my %h = a=>1; for %h.pairs -> $p { $p.value = 5 }; @o.push((%h).gist); @o.join("|") })).raku,
    Q｢"\{a => 5}"｣;
is (e({ my @o; my @a = 1,2; @o.push((@a.map(-> $x { $x })[0].VAR.^name).gist); @o.join("|") })).raku,
    Q｢"Scalar"｣;
is (e({ my @o; my @a = 1,2; @o.push((@a.map(-> Int $x { $x })[0].VAR.^name).gist); @o.join("|") })).raku,
    Q｢"Int"｣;
is (e({ my @o; sub f($x) { $x }; my $v = 1; @o.push((f($v).VAR.^name).gist); @o.join("|") })).raku,
    Q｢"Scalar"｣;
is (e({ my @o; sub f($x) { $x }; my $v = 1; sub g(\r) { r = 3 }; g(f($v)); CATCH { default { @o.push((.^name).gist) } }; @o.join("|") })).raku,
    Q｢Any｣;
is (e({ my @o; my @a = 1,2; my @b = @a.map(-> $x { $x }); @b[0] = 5; @o.push((@a, @b).gist); @o.join("|") })).raku,
    Q｢"([1 2] [5 2])"｣;
is (e({ my @o; my @a = 1,2; @o.push((@a.map({ $_ })[0].VAR.^name).gist); @o.join("|") })).raku,
    Q｢"Scalar"｣;
is (e({ my @o; my @a = [1,2],[3]; @o.push((@a.map(-> $x { [$x].elems }).join, @a.grep(-> $x { [$x].elems == 1 }).elems, @a.first(-> $x { [$x].elems == 1 }).raku).gist); @o.join("|") })).raku,
    Q｢"(11 2 \$[1, 2])"｣;
is (e({ my @o; my @a = [1,2],[3]; @a.map(-> $x { $x.push(9) }).eager; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[[1 2 9] [3 9]]"｣;
is (e({ my @o; my @a = [1,2],[3]; @o.push((@a.map(-> $x, $y { [$x].elems, [$y].elems }).raku).gist); @o.push((@a.grep(-> $x, $y { [$x].elems == 1 }).elems).gist); @o.join("|") })).raku,
    Q｢"((1, 1),).Seq|1"｣;
is (e({ my @o; my @a = 1,2,3; my $s = @a.map(-> $x is copy { $x++; $x }); @o.push(($s.join, @a).gist); @o.join("|") })).raku,
    Q｢"(234 [1 2 3])"｣;
is (e({ my @o; my @a = 1,2,3; my @c = @a.map(-> $x { -> { $x } }); @a = 7,8,9; @o.push((@c.map({ $_() }).join).gist); @o.join("|") })).raku,
    Q｢"123"｣;
is (e({ my @o; my @a = 1,2,3; @o.push((@a.map({ $^x + 1 }).join).gist); my $v = 5; @a[0] := $v; @o.push((@a.map({ $v++; $^x }).join).gist); @o.join("|") })).raku,
    Q｢"234|523"｣;
