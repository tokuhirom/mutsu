use Test;

# A Proxy that a map or a gather answers is read before the next element is made
# (#24237).
plan 39;

# The value of `c`, or the name of the exception it throws.
sub e(&c) { my $r = try c(); $! ?? $!.^name !! $r }

is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $ { }); my @a = (^3).map({ $v = $_; $p }); @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[0 1 2]"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $ { }); my @a = gather { for ^3 { $v = $_; take $p } }; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[0 1 2]"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $ { }); my @a = (^3).map({ $v = $_; $p }).list; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[2 2 2]"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $ { }); my @a = (^3).map({ $v = $_; $p }).eager; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[2 2 2]"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $ { }); @o.push(((^3).map({ $v = $_; $p }).join(",")).gist); @o.join("|") })).raku,
    Q｢"0,1,2"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $ { }); my @a; @a.push((^3).map({ $v = $_; $p }).Slip); @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[2 2 2]"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $ { }); my @a = do for ^3 { $v = $_; $p }; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[2 2 2]"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $ { }); my @a = [(^3).map({ $v = $_; $p })]; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[0 1 2]"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $ { }); my @a = (^3).map({ $v = $_; $p }).map({ $_ + 10 }); @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[10 11 12]"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $ { }); my @a = (^3).map({ $v = $_; $p }).grep(* > 0); @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[1 2]"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $ { }); my %h = (^3).map({ $v = $_; |("k$_", $p) }); @o.push((%h).gist); @o.join("|") })).raku,
    Q｢"\{k0 => 0, k1 => 1, k2 => 2}"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $ { }); my @a = (0,1,2).map({ $v = $_; $p }); @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[0 1 2]"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $ { }); my @s = 0,1,2; my @a = @s.map({ $v = $_; $p }); @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[0 1 2]"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $ { }); my @a = <a b>.kv.map(-> $k, $x { $v = $x; $p }); @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[a b]"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $ { }); my @a = (^3).map({ $v = $_; $p }).reverse; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[2 2 2]"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $ { }); my @a = (^3).map({ $v = $_; $p }).sort; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[2 2 2]"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $ { }); my @a = |(^3).map({ $v = $_; $p }), 9; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[2 2 2 9]"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $ { }); my int @a = (^3).map({ $v = $_; $p }); @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[0 1 2]"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $ { }); my Int @a = (^3).map({ $v = $_; $p }); @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[0 1 2]"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $ { }); sub f(*@a) { @a }; @o.push((f((^3).map({ $v = $_; $p }))).gist); @o.join("|") })).raku,
    Q｢"[2 2 2]"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $ { }); my @a = (^3).map: { $v = $_; $p }; @a[0] = 5; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[5 1 2]"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $ { }); my ($a, $b, $c) = (^3).map({ $v = $_; $p }); @o.push(($a, $b, $c).gist); @o.join("|") })).raku,
    Q｢"(0 1 2)"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $ { }); my $s = (^3).map({ $v = $_; $p }).Set; @o.push(($s.keys.sort).gist); @o.join("|") })).raku,
    Q｢"(0 1 2)"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $x { $v = $x }); my $s = (^3).map({ $v = $_; $p }).cache; @o.push(($s.join(",")).gist); $s[0] = 9; @o.push(($v).gist); @o.join("|") })).raku,
    Q｢"2,2,2|9"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $x { $v = $x }); my @a = (^3).map({ last $p if $_ == 1; $v = $_; $p }); @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"X::Multi::NoMatch"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $x { $v = $x }); my @a = (^3).map({ next if $_ == 1; $v = $_; $p }); @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[0 2]"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $x { $v = $x }); my @a = (^4).map({ $v = $_; |($p, 7) }); @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[0 7 1 7 2 7 3 7]"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $x { $v = $x }); my @a = (^4).map(-> $a, $b { $v = $a + $b; $p }); @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[1 5]"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $x { $v = $x }); my @b = 1,2,3; my @a = @b.map({ $_++; $v = $_; $p }); @o.push((@a, @b).gist); @o.join("|") })).raku,
    Q｢"([2 3 4] [2 3 4])"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $x { $v = $x }); my @a = gather { take $p for 1; $v = 3; take $p; $v = 4 }; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[(Any) 3]"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $x { $v = $x }); sub g { take $p }; my @a = gather { for ^3 { $v = $_; g } }; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[0 1 2]"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $x { $v = $x }); my @a = gather { for ^3 { $v = $_; take-rw $p } }; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[0 1 2]"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $x { $v = $x }); @o.push(((^3).map({ $v = $_; $p }).sum).gist); @o.join("|") })).raku,
    Q｢"3"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $x { $v = $x }); @o.push(((^3).map({ $v = $_; $p }).Bag.total).gist); @o.push(((^3).map({ $v = $_; $p }).Array).gist); @o.join("|") })).raku,
    Q｢"3|[0 1 2]"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $x { $v = $x }); @o.push(((^3).map({ $v = $_; $p }).max).gist); @o.push(((^3).map({ $v = $_; $p }).sort).gist); @o.join("|") })).raku,
    Q｢"2|(2 2 2)"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $x { $v = $x }); my @a; @a.append((^3).map({ $v = $_; $p })); @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[2 2 2]"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $x { $v = $x }); my @a = (^3).map({ $v = $_; $p }).map({ $_ }); @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[0 1 2]"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $x { $v = $x }); my @a = (^3).map({ $p = $_ }); @o.push((@a).gist); @a[0] = 7; @o.push((@a, $v).gist); @o.join("|") })).raku,
    Q｢"[0 1 2]|([7 1 2] 2)"｣;
is (e({ my @o; my $v; my $p := Proxy.new(FETCH => { die "x" if $v == 1; $v }, STORE => -> $, $x { $v = $x }); my @a; try { @a = (^3).map({ $v = $_; $p }) }; @o.push(($!.message, $v, @a).gist); @o.join("|") })).raku,
    Q｢"(x 1 [])"｣;
