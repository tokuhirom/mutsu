use Test;

plan 44;

# Loops over native arrays hand the elements on themselves, and a `Proxy` as
# the topic is stored through by `s///`, `tr///` and `~~ s///`.

is do { my $s="aa"; my $p := Proxy.new(FETCH => { $s }, STORE => -> $, $v { $s = $v }); given $p { s/a/q/; $_ ~~ s/a/z/; tr/q/w/ }; ($s).gist }, 'wz',
    'my $s="aa"; my $p := Proxy.new(FETCH => { $s }, STORE => -> $, $v { $s = $v }); given $p { s/a/q/; $_ ~~ s/a/z/; tr/q/w/ }';
is do { my $s="aa"; my $p := Proxy.new(FETCH => { $s }, STORE => -> $, $v { $s = $v }); given $p { $_ ~~ tr/a/z/ }; ($s).gist }, 'zz',
    'my $s="aa"; my $p := Proxy.new(FETCH => { $s }, STORE => -> $, $v { $s = $v }); given $p { $_ ~~ tr/a/z/ }';
is do { my $s="aa"; my $p := Proxy.new(FETCH => { $s }, STORE => -> $, $v { $s = $v }); given $p { $_ ~~ /a { $s = "q" }/ }; ($s).gist }, 'q',
    'my $s="aa"; my $p := Proxy.new(FETCH => { $s }, STORE => -> $, $v { $s = $v }); given $p { $_ ~~ /a { $s = "q" }/ }';
is do { my str @a = "a","b"; for @a { $_ ~~ /a/; $_ = "x" }; (@a).gist }, '[x x]',
    'my str @a = "a","b"; for @a { $_ ~~ /a/; $_ = "x" }';
is do { my str @a = "a","b"; for @a { $_ ~~ s/zz/a/; $_ = "x" }; (@a).gist }, '[x x]',
    'my str @a = "a","b"; for @a { $_ ~~ s/zz/a/; $_ = "x" }';
is do { my str @a = "a","b"; for @a { my $x = "k"; $x ~~ s/k/l/; $_ ~= $x }; (@a).gist }, '[al bl]',
    'my str @a = "a","b"; for @a { my $x = "k"; $x ~~ s/k/l/; $_ ~= $x }';
is do { my str @a = "a","b"; for @a { my $x = S/a/w/; $_ = $x }; (@a).gist }, '[w b]',
    'my str @a = "a","b"; for @a { my $x = S/a/w/; $_ = $x }';
is do { my str @a = "a","b"; for @a { my $x = TR/a/w/; $_ = $x }; (@a).gist }, '[w b]',
    'my str @a = "a","b"; for @a { my $x = TR/a/w/; $_ = $x }';
is do { my str @a = "aba","b"; for @a { s:g/a/q/ }; (@a).gist }, '[qbq b]',
    'my str @a = "aba","b"; for @a { s:g/a/q/ }';
is do { my str @a = "aba","b"; for @a { s[a] = "zz" }; (@a).gist }, '[zzba b]',
    'my str @a = "aba","b"; for @a { s[a] = "zz" }';
is do { my int @a = 11,2; for @a { try s/1/x/ }; (@a).gist }, '[11 2]',
    'my int @a = 11,2; for @a { try s/1/x/ }';
is do { my int @a = 1,2,3,4; for @a -> $x is rw, $y is rw { ($x,$y) = ($y,$x) }; (@a).gist }, '[2 1 4 3]',
    'my int @a = 1,2,3,4; for @a -> $x is rw, $y is rw { ($x,$y) = ($y,$x) }';
is do { my num @a = 1e0,2e0; for @a <-> $x, $y { $x += $y }; (@a).gist }, '[3 2]',
    'my num @a = 1e0,2e0; for @a <-> $x, $y { $x += $y }';
is do { my str @a = "a","b"; for @a <-> $x, $y { $x ~= $y }; (@a).gist }, '[ab b]',
    'my str @a = "a","b"; for @a <-> $x, $y { $x ~= $y }';
is do { my int @a = 1,2; for @a { atomic-fetch-add($_, 3) }; (@a).gist }, '[4 5]',
    'my int @a = 1,2; for @a { atomic-fetch-add($_, 3) }';
is do { my int @a = 1,2; cas(@a[0], 1, 7); (@a).gist }, '[7 2]',
    'my int @a = 1,2; cas(@a[0], 1, 7)';
is do { my int @a = 1,2; for @a { cas($_, 1, 7) }; (@a).gist }, '[7 2]',
    'my int @a = 1,2; for @a { cas($_, 1, 7) }';
is do { my int @a = 1,2; for @a <-> $x { cas($x, 1, 7) }; @a[0]++; push @a, 3; (@a).gist }, '[8 2 3]',
    'my int @a = 1,2; for @a <-> $x { cas($x, 1, 7) }; @a[0]++; push @a, 3';
is do { my int @a = 1,2; for @a -> $v is rw { $v += 5 }; (@a).gist }, '[6 7]',
    'my int @a = 1,2; for @a -> $v is rw { $v += 5 }';
is do { my int @a = 1,2; for @a <-> $v { my $b = { $v++ }; $b() }; (@a).gist }, '[2 3]',
    'my int @a = 1,2; for @a <-> $v { my $b = { $v++ }; $b() }';
is do { my int @a = 1,2; sub f($x is rw) { $x = 7 }; f(@a[0]); (@a).gist }, '[7 2]',
    'my int @a = 1,2; sub f($x is rw) { $x = 7 }; f(@a[0])';
is do { my int @a = 1,2; sub f(int $x is rw) { $x = 7 }; f(@a[0]); (@a).gist }, '[7 2]',
    'my int @a = 1,2; sub f(int $x is rw) { $x = 7 }; f(@a[0])';
is do { my int @a = 1,2; for @a.kv -> $k, $v is rw { $v++ }; (@a).gist }, '[2 3]',
    'my int @a = 1,2; for @a.kv -> $k, $v is rw { $v++ }';
is do { my str @a = "a","b"; s/a/q/ for @a; (@a).gist }, '[q b]',
    'my str @a = "a","b"; s/a/q/ for @a';
is do { my int @a = 1,2; cas(@a[0], 1, 5); (@a).gist }, '[5 2]',
    'my int @a = 1,2; cas(@a[0], 1, 5)';
is do { my int @a = 1,2; atomic-fetch-add(@a[0], 5); (@a).gist }, '[6 2]',
    'my int @a = 1,2; atomic-fetch-add(@a[0], 5)';
is do { my int @a = 1,2; atomic-assign(@a[0], 5); (@a).gist }, '[5 2]',
    'my int @a = 1,2; atomic-assign(@a[0], 5)';
is do { my int @a = 1,2; for @a -> int $x is rw { $x = 8 }; (@a).gist }, '[8 8]',
    'my int @a = 1,2; for @a -> int $x is rw { $x = 8 }';
is do { my int @a = 1,2; for @a -> Int $x is rw { $x = 8 }; (@a).gist }, '[8 8]',
    'my int @a = 1,2; for @a -> Int $x is rw { $x = 8 }';
is do { my int @a = 1,2,3,4; for @a -> $x is rw, $y is rw { ($x,$y) = ($y,$x) }; (@a).gist }, '[2 1 4 3]',
    'my int @a = 1,2,3,4; for @a -> $x is rw, $y is rw { ($x,$y) = ($y,$x) }';
is do { my int @a = 1,2; for @a -> $x is rw, $y is rw { ($x,$y) = ($y,$x) }; (@a).gist }, '[2 1]',
    'my int @a = 1,2; for @a -> $x is rw, $y is rw { ($x,$y) = ($y,$x) }';
is do { my int @a = 1,2; for @a -> $x is rw, $y is rw { ($x,$y) = (7,8) }; (@a).gist }, '[7 8]',
    'my int @a = 1,2; for @a -> $x is rw, $y is rw { ($x,$y) = (7,8) }';
is do { my int @a = 1,2; for @a -> $x is rw { ($x,) = (7,) }; (@a).gist }, '[7 7]',
    'my int @a = 1,2; for @a -> $x is rw { ($x,) = (7,) }';
is do { my int @a = 1,2; for @a -> $x is rw { my $q; ($x,$q) = (7,8) }; (@a).gist }, '[7 7]',
    'my int @a = 1,2; for @a -> $x is rw { my $q; ($x,$q) = (7,8) }';
is do { my int @a = 1,2; sub f($x is rw,$y is rw) { ($x,$y) = ($y,$x) }; f(@a[0],@a[1]); (@a).gist }, '[2 1]',
    'my int @a = 1,2; sub f($x is rw,$y is rw) { ($x,$y) = ($y,$x) }; f(@a[0],@a[1])';
is do { my str @a = "a","b"; for @a { s/a/q/ }; (@a).gist }, '[q b]',
    'my str @a = "a","b"; for @a { s/a/q/ }';
is do { my str @a = "a","b"; for @a { tr/a/q/ }; (@a).gist }, '[q b]',
    'my str @a = "a","b"; for @a { tr/a/q/ }';
is do { my str @a = "a","b"; for @a -> $v is rw { $v ~~ s/a/q/ }; (@a).gist }, '[q b]',
    'my str @a = "a","b"; for @a -> $v is rw { $v ~~ s/a/q/ }';
is do { my str @a = "a","b"; my $v := @a[0]; $v ~~ s/a/q/; (@a).gist }, '[q b]',
    'my str @a = "a","b"; my $v := @a[0]; $v ~~ s/a/q/';
is do { my str @a = "a","b"; @a[0] ~~ s/a/q/; (@a).gist }, '[q b]',
    'my str @a = "a","b"; @a[0] ~~ s/a/q/';
is do { my str @a = "a","b"; $_ ~~ s/a/q/ for @a; (@a).gist }, '[q b]',
    'my str @a = "a","b"; $_ ~~ s/a/q/ for @a';
is do { my str @a = "a","b"; tr/a/q/ for @a; (@a).gist }, '[q b]',
    'my str @a = "a","b"; tr/a/q/ for @a';
is do { my str @a = "a","b"; given @a[0] { s/a/q/ }; (@a).gist }, '[q b]',
    'my str @a = "a","b"; given @a[0] { s/a/q/ }';
is do { my str @a = "a","b"; s/a/q/ given @a[0]; (@a).gist }, '[q b]',
    'my str @a = "a","b"; s/a/q/ given @a[0]';
