use Test;

plan 41;

# What a collecting loop keeps of each pass: compared with Rakudo 2026.11.

is do { my @a=1,2,3; my $r := (do for @a { my $q = $_ + 1; $q }); $r[0]++; $r[1] = "x"; join("", ($r, @a,).map(*.gist)) }, '(3 x 4)[1 2 3]',
    'my @a=1,2,3; my $r := (do for @a { my $q = $_ + 1; $q }); $r[0]++; $r[1] = "x"';
is do { my @a=1,2,3; my $r := (do for @a { my $q = $_ + 1; $q }); $r[0] = Nil; ($r).gist }, '((Any) 3 4)',
    'my @a=1,2,3; my $r := (do for @a { my $q = $_ + 1; $q }); $r[0] = Nil';
is do { my @a=1,2,3; my $r := (do for @a { my $q = $_ + 1 }); $r[0]++; ($r).gist }, '(3 3 4)',
    'my @a=1,2,3; my $r := (do for @a { my $q = $_ + 1 }); $r[0]++';
is do { my @a=1,2,3; my $r := (do for @a { my $q; $q }); $r[0] = 4; ($r).gist }, '(4 (Any) (Any))',
    'my @a=1,2,3; my $r := (do for @a { my $q; $q }); $r[0] = 4';
is do { my @a=1,2,3; my $r := (do for @a { my $q = [$_]; $q }); $r[0].push(4); $r[1] = 7; ($r).gist }, '([1 4] 7 [3])',
    'my @a=1,2,3; my $r := (do for @a { my $q = [$_]; $q }); $r[0].push(4); $r[1] = 7';
is do { my @a=1,2,3; my $r := (do for @a { my $q = $_; $q = $_ * 2; $q }); $r[0]++; ($r).gist }, '(3 4 6)',
    'my @a=1,2,3; my $r := (do for @a { my $q = $_; $q = $_ * 2; $q }); $r[0]++';
is do { my @a=1,2,3; my @c; my $r := (do for @a { my $q = $_; @c.push({ $q }); $q }); $r[0] = 7; (@c[0]()).gist }, '7',
    'my @a=1,2,3; my @c; my $r := (do for @a { my $q = $_; @c.push({ $q }); $q }); $r[0] = 7';
is do { my @a=1,2,3; my @c; my $r := (do for @a { my $q = $_; @c.push($q); $q }); $r[0] = 7; (@c).gist }, '[1 2 3]',
    'my @a=1,2,3; my @c; my $r := (do for @a { my $q = $_; @c.push($q); $q }); $r[0] = 7';
is do { my @a=1,2,3; my @c; my $r := (do for @a { my $q = $_; @c[$_] := $q; $q }); $r[0] = 7; (@c).gist }, '[(Any) 7 2 3]',
    'my @a=1,2,3; my @c; my $r := (do for @a { my $q = $_; @c[$_] := $q; $q }); $r[0] = 7';
is do { sub f($x is rw) { $x = 5 }; my $r := (do for 1..3 { my $q = $_; f($q); $q }); $r[0]++; ($r).gist }, '(6 5 5)',
    'sub f($x is rw) { $x = 5 }; my $r := (do for 1..3 { my $q = $_; f($q); $q }); $r[0]++';
is do { my @k; sub f($x is rw) { @k.push: { $x } }; my $r := (do for 1..3 { my $q = $_; f($q); $q }); $r[0]++; (@k[0]()).gist }, '2',
    'my @k; sub f($x is rw) { @k.push: { $x } }; my $r := (do for 1..3 { my $q = $_; f($q); $q }); $r[0]++';
is do { my $r := (do for 1..3 { my $q = $_; next if $q == 2; $q }); $r[0]++; ($r).gist }, '(2 3)',
    'my $r := (do for 1..3 { my $q = $_; next if $q == 2; $q }); $r[0]++';
is do { my $r := (do for 1..3 { my Int $q = $_; $q }); try { $r[0] = "a" }; ($r).gist }, '(1 2 3)',
    'my $r := (do for 1..3 { my Int $q = $_; $q }); try { $r[0] = "a" }';
is do { my $r := (do for 1..3 { my $q is default(3) = $_; $q }); $r[0] = Nil; ($r).gist }, '(3 2 3)',
    'my $r := (do for 1..3 { my $q is default(3) = $_; $q }); $r[0] = Nil';
is do { my $r := (do for 1..3 { state $q = 1; $q++; $q }); ($r).gist }, '(4 4 4)',
    'my $r := (do for 1..3 { state $q = 1; $q++; $q })';
is do { my $q = 10; my $r := (do for 1..3 { $q }); $r[0] = 1; ($q).gist }, '1',
    'my $q = 10; my $r := (do for 1..3 { $q }); $r[0] = 1';
is do { my $r := (do for 1..3 { my $q = $_; if $q > 1 { $q } else { 0 } }); $r[1] = 1; ($r).gist }, '(0 1 3)',
    'my $r := (do for 1..3 { my $q = $_; if $q > 1 { $q } else { 0 } }); $r[1] = 1';
is do { my $r := (do for 1..2 { my $q = $_; my $w = $q + 1; $w }); $r[0]++; ($r).gist }, '(3 3)',
    'my $r := (do for 1..2 { my $q = $_; my $w = $q + 1; $w }); $r[0]++';
is do { sub g { my $r := (do for 1..2 { my $q = $_ + 1; $q }); $r[0]++; $r }; join("", (g(), g(),).map(*.gist)) }, '(3 3)(3 3)',
    'sub g { my $r := (do for 1..2 { my $q = $_ + 1; $q }); $r[0]++; $r }';
is do { my @x = (do for 1..3 { my $q = $_ + 1; $q }); join("", (@x, @x.sum,).map(*.gist)) }, '[2 3 4]9',
    'my @x = (do for 1..3 { my $q = $_ + 1; $q })';
is do { my $r = (do for 1..3 { my $q = "a$_"; $q }); join("", ($r.join("-"), $r.sort, $r.map(* ~ "z"),).map(*.gist)) }, 'a1-a2-a3(a1 a2 a3)(a1z a2z a3z)',
    'my $r = (do for 1..3 { my $q = "a$_"; $q })';
is do { my $r := (do for 1..3 { my $q = slip(1,2); $q }); ($r).gist }, '(1 2 1 2 1 2)',
    'my $r := (do for 1..3 { my $q = slip(1,2); $q })';
is do { my $r := (do for 1..3 { my $q = $_ * 1e0; $q }); $r[0] /= 2; ($r).gist }, '(0.5 2 3)',
    'my $r := (do for 1..3 { my $q = $_ * 1e0; $q }); $r[0] /= 2';
is do { my $r := (do for 1..3 { my $q = Any; $q }); $r[0] //= 2; ($r).gist }, '(2 (Any) (Any))',
    'my $r := (do for 1..3 { my $q = Any; $q }); $r[0] //= 2';
is do { my @a = 1, 2; my @o = 5, 6; ((do for @a { do for @o { $_ // 7 } })).gist }, '((5 6) (5 6))',
    'my @a = 1, 2; my @o = 5, 6';
is do { my @a = 1, 2; my @o = 5, 6; for @a { my $r := (do for @o { $_ // 7 }); $r[0]++ }; join("", (@o, @a,).map(*.gist)) }, '[7 6][1 2]',
    'my @a = 1, 2; my @o = 5, 6; for @a { my $r := (do for @o { $_ // 7 }); $r[0]++ }';
is do { my @a = 1, 2; my @o = 5, 6; for @a -> $z { my $r := (do for @o { $_ // 7 }); $r[0]++ }; join("", (@o, @a,).map(*.gist)) }, '[7 6][1 2]',
    'my @a = 1, 2; my @o = 5, 6; for @a -> $z { my $r := (do for @o { $_ // 7 }); $r[0]++ }';
is do { my @a; my $r := (do for 1, 2 { @a[$_] }); $r[0] = 4; (@a).gist }, '[(Any) 4]',
    'my @a; my $r := (do for 1, 2 { @a[$_] }); $r[0] = 4';
is do { my %h; my $r := (do for 1, 2 { %h{$_} }); join("", ($r.sort, $r.unique, $r.elems, $r.first, $r.max, $r.reverse, $r.head, $r.Array,).map(*.gist)) }, '((Any) (Any))((Any))2(Any)-Inf((Any) (Any))(Any)[(Any) (Any)]',
    'my %h; my $r := (do for 1, 2 { %h{$_} })';
is do { my @a = 1,2; my $r := do for @a -> $x is copy { $x }; $r[0] = 9; join("", ($r, @a,).map(*.gist)) }, '(9 2)[1 2]',
    'my @a = 1,2; my $r := do for @a -> $x is copy { $x }; $r[0] = 9';
is do { my @a = 1,2; my $r := do for @a { (my $q = 3) }; $r[0] = 9; ($r).gist }, '(9 3)',
    'my @a = 1,2; my $r := do for @a { (my $q = 3) }; $r[0] = 9';
is do { my @a = 1,2; my $r := do for @a -> $x is copy, $y is copy { $y }; $r[0] = 9; join("", ($r, @a,).map(*.gist)) }, '(9)[1 2]',
    'my @a = 1,2; my $r := do for @a -> $x is copy, $y is copy { $y }; $r[0] = 9';
is do { my @a = 1,2; my $r := do for @a -> $x is copy { if 1 { $x } }; $r[0] = 9; join("", ($r, @a,).map(*.gist)) }, '(9 2)[1 2]',
    'my @a = 1,2; my $r := do for @a -> $x is copy { if 1 { $x } }; $r[0] = 9';
is do { my @a = 1,2; my $r := do for @a -> $x is copy { $x // 3 }; $r[0] = 9; join("", ($r, @a,).map(*.gist)) }, '(9 2)[1 2]',
    'my @a = 1,2; my $r := do for @a -> $x is copy { $x // 3 }; $r[0] = 9';
is do { my @a = 1,2; my $r := do for @a -> $x is copy { ($x) }; $r[0] = 9; join("", ($r, @a,).map(*.gist)) }, '(9 2)[1 2]',
    'my @a = 1,2; my $r := do for @a -> $x is copy { ($x) }; $r[0] = 9';
is do { my @a = 1,2; my $r := do for @a -> $x is copy { $x = 5 }; $r[0] = 9; join("", ($r, @a,).map(*.gist)) }, '(9 5)[1 2]',
    'my @a = 1,2; my $r := do for @a -> $x is copy { $x = 5 }; $r[0] = 9';
is do { my @a = 1,2; my $r := do for @a -> $x is copy { $x++; $x }; $r[0] = 9; join("", ($r, @a,).map(*.gist)) }, '(9 3)[1 2]',
    'my @a = 1,2; my $r := do for @a -> $x is copy { $x++; $x }; $r[0] = 9';
is do { my @a = 1,2; my $r := do for @a { my $q = 3; ($q) }; $r[0] = 9; ($r).gist }, '(9 3)',
    'my @a = 1,2; my $r := do for @a { my $q = 3; ($q) }; $r[0] = 9';
is do { my @a = 1,2; my $r := do for @a { ((my $q = 3)) }; $r[0] = 9; ($r).gist }, '(9 3)',
    'my @a = 1,2; my $r := do for @a { ((my $q = 3)) }; $r[0] = 9';
is do { my @a = 1,2; my $r := do for @a <-> $x { $x }; $r[0] = 9; join("", ($r, @a,).map(*.gist)) }, '(9 2)[9 2]',
    'my @a = 1,2; my $r := do for @a <-> $x { $x }; $r[0] = 9';
is do { my @a = 1,2; my $r := do for @a { (state $q = 3)++; $q }; $r[0] = 9; ($r).gist }, '(9 9)',
    'my @a = 1,2; my $r := do for @a { (state $q = 3)++; $q }; $r[0] = 9';
