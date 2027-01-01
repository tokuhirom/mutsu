use Test;

plan 64;

# A closure made before its variable is handed out (to a call, a `:=`, a loop, a
# list or a pair) sees what is stored through the other name

is do { my $out; sub r(\x) { x = 7 }; if 1 { my $c = 1; my $f = { $c ~ "a" }; r($c); $out = ($f()) }; ($out).gist }, '7a',
    'my $out; sub r(x) { x = 7 }; if 1 { my $c = 1; my $f = { $c ~ "a" }; r($c); $out = ($f()) }';
is do { sub r(\x) { x = 7 }; my @f; for ^3 { my $c = $_; @f.push: { $c ~ "a" }; r($c) if $_ == 1 }; (@f.map({ $_() })).gist }, '(0a 7a 2a)',
    'sub r(x) { x = 7 }; my @f; for ^3 { my $c = $_; @f.push: { $c ~ "a" }; r($c) if $_ == 1 }';
is do { sub r(\x) { x = 7 }; my @f; for ^3 -> $k is copy { @f.push: { $k ~ "a" }; r($k) if $k == 1 }; (@f.map({ $_() })).gist }, '(0a 7a 2a)',
    'sub r(x) { x = 7 }; my @f; for ^3 -> $k is copy { @f.push: { $k ~ "a" }; r($k) if $k == 1 }';
is do { sub r(\x) { x ~ 1 }; my @f; for ^3 -> $k { @f.push: { $k ~ "a" }; r($k) }; (@f.map({ $_() })).gist }, '(0a 1a 2a)',
    'sub r(x) { x ~ 1 }; my @f; for ^3 -> $k { @f.push: { $k ~ "a" }; r($k) }';
is do { sub r(\x) { x ~ 1 }; my @a = 1,2,3; my @f; for ^3 { my $c := @a[$_]; @f.push: { $c ~ "a" }; r($c) }; @a[0] = 9; (@f.map({ $_() })).gist }, '(9a 2a 3a)',
    'sub r(x) { x ~ 1 }; my @a = 1,2,3; my @f; for ^3 { my $c := @a[$_]; @f.push: { $c ~ "a" }; r($c) }; @a[0] = 9';
is do { sub r(\x) { x = 7 }; my @a = 1,2,3; my @f; for ^3 { my $c := @a[$_]; @f.push: { $c ~ "a" }; r($c) if $_ == 1 }; (@f.map({ $_() })).gist }, '(1a 7a 3a)',
    'sub r(x) { x = 7 }; my @a = 1,2,3; my @f; for ^3 { my $c := @a[$_]; @f.push: { $c ~ "a" }; r($c) if $_ == 1 }';
is do { sub r(\x) { x = 7 }; my @a = 1,2,3; my @f; for @a -> $c is rw { @f.push: { $c ~ "a" }; r($c) if $c == 1 }; join("", (@f.map({ $_() }), @a,).map(*.gist)) }, '(7a 2a 3a)[7 2 3]',
    'sub r(x) { x = 7 }; my @a = 1,2,3; my @f; for @a -> $c is rw { @f.push: { $c ~ "a" }; r($c) if $c == 1 }';
is do { sub r(\x) { x = 7 }; my @f; my $i = 0; while $i < 3 { my $c = $i; @f.push: { $c ~ "a" }; r($c) if $i == 1; $i++ }; (@f.map({ $_() })).gist }, '(0a 7a 2a)',
    'sub r(x) { x = 7 }; my @f; my $i = 0; while $i < 3 { my $c = $i; @f.push: { $c ~ "a" }; r($c) if $i == 1; $i++ }';
is do { sub r(\x) { x = 7 }; my @f; loop (my $i = 0; $i < 3; $i++) { my $c = $i; @f.push: { $c ~ "a" }; r($c) if $i == 1 }; (@f.map({ $_() })).gist }, '(0a 7a 2a)',
    'sub r(x) { x = 7 }; my @f; loop (my $i = 0; $i < 3; $i++) { my $c = $i; @f.push: { $c ~ "a" }; r($c) if $i == 1 }';
is do { sub r(\x) { x = 7 }; my @f; loop (my $i = 0; $i < 3; $i++) { @f.push: { $i ~ "a" }; r(my $z = $i) }; (@f.map({ $_() })).gist }, '(3a 3a 3a)',
    'sub r(x) { x = 7 }; my @f; loop (my $i = 0; $i < 3; $i++) { @f.push: { $i ~ "a" }; r(my $z = $i) }';
is do { sub r(\x) { x = 7 }; my @f; (^3).map({ my $c = $_; @f.push: { $c ~ "a" }; r($c) if $_ == 1 }); (@f.map({ $_() })).gist }, '(0a 7a 2a)',
    'sub r(x) { x = 7 }; my @f; (^3).map({ my $c = $_; @f.push: { $c ~ "a" }; r($c) if $_ == 1 })';
is do { sub r(\x) { x = 7 }; my @f; for ^3 { my $c = $_; my $g = { $c ~ "a" }; @f.push: { $g() ~ $c }; r($c) if $_ == 1 }; (@f.map({ $_() })).gist }, '(0a0 7a7 2a2)',
    'sub r(x) { x = 7 }; my @f; for ^3 { my $c = $_; my $g = { $c ~ "a" }; @f.push: { $g() ~ $c }; r($c) if $_ == 1 }';
is do { my $out; sub r(\x) { x = 7 }; unless 0 { my $c = 1; my $f = sub { $c ~ "a" }; r($c); $out = ($f()) }; ($out).gist }, '7a',
    'my $out; sub r(x) { x = 7 }; unless 0 { my $c = 1; my $f = sub { $c ~ "a" }; r($c); $out = ($f()) }';
is do { my $out; sub r(\x) { x = 7 }; given 5 { my $c = 1; my $f = sub { $c ~ "a" }; r($c); $out = ($f()) }; ($out).gist }, '7a',
    'my $out; sub r(x) { x = 7 }; given 5 { my $c = 1; my $f = sub { $c ~ "a" }; r($c); $out = ($f()) }';
is do { my $out; sub r($x is rw) { $x = 7 }; if 1 { my Int $c = 1; my $f = -> $y { $c ~ $y }; r($c); $out = ($f("b")) }; ($out).gist }, '7b',
    'my $out; sub r($x is rw) { $x = 7 }; if 1 { my Int $c = 1; my $f = -> $y { $c ~ $y }; r($c); $out = ($f("b")) }';
is do { sub r($x is rw) { $x++ }; my @f; for ^3 { my Int $c = $_; @f.push: -> $y { $c ~ $y }; r($c); r($c) }; (@f.map({ $_("b") })).gist }, '(2b 3b 4b)',
    'sub r($x is rw) { $x++ }; my @f; for ^3 { my Int $c = $_; @f.push: -> $y { $c ~ $y }; r($c); r($c) }';
is do { my $out; sub r(\x) { x = { 7 } }; if 1 { my &c = { 1 }; my $f = { c() }; r(&c); $out = ($f()) }; ($out).gist }, '7',
    'my $out; sub r(x) { x = { 7 } }; if 1 { my &c = { 1 }; my $f = { c() }; r(&c); $out = ($f()) }';
is do { my $out; sub r(\x) { x = { 7 } }; if 1 { my &c = { 1 }; my $f = { c() }; r(&c); $out = (c()) }; ($out).gist }, '7',
    'my $out; sub r(x) { x = { 7 } }; if 1 { my &c = { 1 }; my $f = { c() }; r(&c); $out = (c()) }';
is do { my $out; sub r(\x) { x = { 7 } }; if 1 { my &c = { 1 }; my $f = { &c() }; r(&c); $out = ($f()) }; ($out).gist }, '7',
    'my $out; sub r(x) { x = { 7 } }; if 1 { my &c = { 1 }; my $f = { &c() }; r(&c); $out = ($f()) }';
is do { my $out; sub r(\x) { x = { 7 } }; if 1 { my &c = { 1 }; my $f = { my $q = &c; $q() }; r(&c); $out = ($f()) }; ($out).gist }, '7',
    'my $out; sub r(x) { x = { 7 } }; if 1 { my &c = { 1 }; my $f = { my $q = &c; $q() }; r(&c); $out = ($f()) }';
is do { my $out; sub r(\x) { x = { 7 } }; if 1 { my $f; { my &c = { 1 }; $f = { c() }; r(&c) }; $out = ($f()) }; ($out).gist }, '7',
    'my $out; sub r(x) { x = { 7 } }; if 1 { my $f; { my &c = { 1 }; $f = { c() }; r(&c) }; $out = ($f()) }';
is do { my $out; sub r(\x) { x = { 7 } }; { my &c = { 1 }; my $f = { c() }; r(&c); $out = ($f()) }; ($out).gist }, '7',
    'my $out; sub r(x) { x = { 7 } }; { my &c = { 1 }; my $f = { c() }; r(&c); $out = ($f()) }';
is do { my $out; sub r(\x) { x = { 7 } }; if 1 { my &c = { 1 }; my $f = { c() }; my $z := &c; $z = { 7 }; $out = ($f()) }; ($out).gist }, '7',
    'my $out; sub r(x) { x = { 7 } }; if 1 { my &c = { 1 }; my $f = { c() }; my $z := &c; $z = { 7 }; $out = ($f()) }';
is do { my $out; sub r(\x) { x = { 7 } }; if 1 { my &c = { 1 }; my $f = { c() }; my $g = { &c }; r(&c); $out = ($g()()) }; ($out).gist }, '7',
    'my $out; sub r(x) { x = { 7 } }; if 1 { my &c = { 1 }; my $f = { c() }; my $g = { &c }; r(&c); $out = ($g()()) }';
is do { my $out; sub r(\x) { x = { 7 } }; if 1 { my &c = { 1 }; my $f = { c() }; r(&c); &c = { 8 }; $out = ($f()) }; ($out).gist }, '8',
    'my $out; sub r(x) { x = { 7 } }; if 1 { my &c = { 1 }; my $f = { c() }; r(&c); &c = { 8 }; $out = ($f()) }';
is do { my $out; sub r(\x) { x = { 7 } }; if 1 { my &c = { 1 }; my $f = { c() }; r(&c); r(&c); $out = ($f()) }; ($out).gist }, '7',
    'my $out; sub r(x) { x = { 7 } }; if 1 { my &c = { 1 }; my $f = { c() }; r(&c); r(&c); $out = ($f()) }';
is do { my $out; if 1 { my &c = { 1 }; my $f = { c() }; (sub (\x) { x = { 7 } })(&c); $out = ($f()) }; ($out).gist }, '7',
    'my $out; if 1 { my &c = { 1 }; my $f = { c() }; (sub (x) { x = { 7 } })(&c); $out = ($f()) }';
is do { my $out; sub r(\x) { x = { 7 } }; if 1 { my &c = sub { 1 }; my $f = sub { c() }; r(&c); $out = ($f()) }; ($out).gist }, '7',
    'my $out; sub r(x) { x = { 7 } }; if 1 { my &c = sub { 1 }; my $f = sub { c() }; r(&c); $out = ($f()) }';
is do { my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; for $c { $_ = 7 }; $out = ($f()) }; ($out).gist }, '7a',
    'my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; for $c { $_ = 7 }; $out = ($f()) }';
is do { my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; my @a := ($c, 1); @a[0] = 7; $out = ($f()) }; ($out).gist }, '7a',
    'my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; my @a := ($c, 1); @a[0] = 7; $out = ($f()) }';
is do { my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; my $l = ($c, 1); $l[0] = 7; $out = ($f()) }; ($out).gist }, '7a',
    'my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; my $l = ($c, 1); $l[0] = 7; $out = ($f()) }';
is do { my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; my $p = (k => $c); $p.value = 7; $out = ($f()) }; ($out).gist }, '7a',
    'my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; my $p = (k => $c); $p.value = 7; $out = ($f()) }';
is do { my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; my $p = :$c; $p.value = 7; $out = ($f()) }; ($out).gist }, '7a',
    'my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; my $p = :$c; $p.value = 7; $out = ($f()) }';
is do { my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; my $p = \($c); $p[0] = 7; $out = ($f()) }; ($out).gist }, '7a',
    'my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; my $p = ($c); $p[0] = 7; $out = ($f()) }';
is do { my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; ($c, my $d) = 7, 8; $out = ($f()) }; ($out).gist }, '7a',
    'my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; ($c, my $d) = 7, 8; $out = ($f()) }';
is do { my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; my @a; @a[0] := $c; @a[0] = 7; $out = ($f()) }; ($out).gist }, '7a',
    'my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; my @a; @a[0] := $c; @a[0] = 7; $out = ($f()) }';
is do { my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; (1 ?? $c !! 2) = 7; $out = ($f()) }; ($out).gist }, '7a',
    'my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; (1 ?? $c !! 2) = 7; $out = ($f()) }';
is do { my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; my %h := %(a => $c); $out = ($f()) }; ($out).gist }, '1a',
    'my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; my %h := %(a => $c); $out = ($f()) }';
is do { my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; my $g = { $c }; $g() = 7; $out = ($f()) }; ($out).gist }, '7a',
    'my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; my $g = { $c }; $g() = 7; $out = ($f()) }';
is do { my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; my $v = $c.VAR; $v = 7; $out = ($f()) }; ($out).gist }, '1a',
    'my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; my $v = $c.VAR; $v = 7; $out = ($f()) }';
is do { my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; with $c { $_ = 7 }; $out = ($f()) }; ($out).gist }, '7a',
    'my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; with $c { $_ = 7 }; $out = ($f()) }';
is do { my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; $c.=succ; $out = ($f()) }; ($out).gist }, '2a',
    'my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; $c.=succ; $out = ($f()) }';
is do { my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; if 1 -> $y is raw { }; (-> $y is rw { $y = 7 })($c); $out = ($f()) }; ($out).gist }, '7a',
    'my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; if 1 -> $y is raw { }; (-> $y is rw { $y = 7 })($c); $out = ($f()) }';
is do { my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; for ^1 { my $z := $c; $z++ }; $out = ($f()) }; ($out).gist }, '2a',
    'my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; for ^1 { my $z := $c; $z++ }; $out = ($f()) }';
is do { my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; sub h($z is copy) { $z++ }; h($c); $out = ($f()) }; ($out).gist }, '1a',
    'my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; sub h($z is copy) { $z++ }; h($c); $out = ($f()) }';
is do { my $out; if 1 { my $c = "a"; my $f = { $c ~ "a" }; $c ~~ s/a/z/; $out = ($f()) }; ($out).gist }, 'za',
    'my $out; if 1 { my $c = "a"; my $f = { $c ~ "a" }; $c ~~ s/a/z/; $out = ($f()) }';
is do { my $out; if 1 { my $c = "a"; my $f = { $c ~ "a" }; $c.subst-mutate("a","z"); $out = ($f()) }; ($out).gist }, 'za',
    'my $out; if 1 { my $c = "a"; my $f = { $c ~ "a" }; $c.subst-mutate("a","z"); $out = ($f()) }';
is do { my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; my $z := $c; $z = 7; $out = ($f()) }; ($out).gist }, '7a',
    'my $out; if 1 { my $c = 1; my $f = { $c ~ "a" }; my $z := $c; $z = 7; $out = ($f()) }';
is do { my $out; for ^2 { my $c = 1; my $f = { $c ~ "a" }; my $z := $c; $z = 7; $out = ($f()) }; ($out).gist }, '7a',
    'my $out; for ^2 { my $c = 1; my $f = { $c ~ "a" }; my $z := $c; $z = 7; $out = ($f()) }';
is do { my $out; { my $c = 1; my $f = { $c ~ "a" }; my $z := $c; $z = 7; $out = ($f()) }; ($out).gist }, '7a',
    'my $out; { my $c = 1; my $f = { $c ~ "a" }; my $z := $c; $z = 7; $out = ($f()) }';
is do { my $c = 1; my $f = { $c ~ "a" }; my $z := $c; $z = 7; ($f()).gist }, '7a',
    'my $c = 1; my $f = { $c ~ "a" }; my $z := $c; $z = 7';
is do { my &c = {1}; my $f = { c() }; my $z := &c; $z = {7}; ($f()).gist }, '7',
    'my &c = {1}; my $f = { c() }; my $z := &c; $z = {7}';
is do { my $out; if 1 { my &c = { 1 }; my $f = { &c }; my $z := &c; $z = { 7 }; $out = ($f().()) }; ($out).gist }, '7',
    'my $out; if 1 { my &c = { 1 }; my $f = { &c }; my $z := &c; $z = { 7 }; $out = ($f().()) }';
is do { my $out; if 1 { my &c = { 1 }; my $f = { c() }; my \z = &c; z = { 7 }; $out = ($f()) }; ($out).gist }, '7',
    'my $out; if 1 { my &c = { 1 }; my $f = { c() }; my z = &c; z = { 7 }; $out = ($f()) }';
is do { my $out; if 1 { my &c = { 1 }; my $f = { c() }; for &c { $_ = { 7 } }; $out = ($f()) }; ($out).gist }, '7',
    'my $out; if 1 { my &c = { 1 }; my $f = { c() }; for &c { $_ = { 7 } }; $out = ($f()) }';
is do { my $out; if 1 { my &c = { 1 }; my $f = { c() }; given &c { $_ = { 7 } }; $out = ($f()) }; ($out).gist }, '7',
    'my $out; if 1 { my &c = { 1 }; my $f = { c() }; given &c { $_ = { 7 } }; $out = ($f()) }';
is do { my $out; if 1 { my &c = { 1 }; my $f = { c() }; my @a := (&c, 1); @a[0] = { 7 }; $out = ($f()) }; ($out).gist }, '7',
    'my $out; if 1 { my &c = { 1 }; my $f = { c() }; my @a := (&c, 1); @a[0] = { 7 }; $out = ($f()) }';
is do { my &c is default({ 3 }) = { 1 }; my $f = { &c }; sub f(\x) { x = Nil }; f(&c); (c()).gist }, '3',
    'my &c is default({ 3 }) = { 1 }; my $f = { &c }; sub f(x) { x = Nil }; f(&c)';
is do { my $c is default(3) = 1; my $f = { $c }; sub f(\x) { x = Nil }; f($c); ($c).gist }, '3',
    'my $c is default(3) = 1; my $f = { $c }; sub f(x) { x = Nil }; f($c)';
is do { sub r(\x) { }; my @f; for 1,2,3 -> $v { my $c := $v; @f.push: { $c ~ "a" }; r($c) }; if 1 { my $c = 3; r($c); @f.push: { $c ~ "b" } }; (@f.map({ $_() })).gist }, '(1a 2a 3a 3b)',
    'sub r(x) { }; my @f; for 1,2,3 -> $v { my $c := $v; @f.push: { $c ~ "a" }; r($c) }; if 1 { my $c = 3; r($c); @f.push: { $c ~ "b" } }';
is do { sub r(\x) { }; my @f; if 1 { my $c = 3; r($c); @f.push: { $c ~ "b" } }; for 1,2,3 -> $v { my $c := $v; @f.push: { $c ~ "a" }; r($c) }; (@f.map({ $_() })).gist }, '(3b 1a 2a 3a)',
    'sub r(x) { }; my @f; if 1 { my $c = 3; r($c); @f.push: { $c ~ "b" } }; for 1,2,3 -> $v { my $c := $v; @f.push: { $c ~ "a" }; r($c) }';
is do { sub r(\x) { }; my @f; if 1 { my $c = 3; r($c); @f.push: { $c ~ "b" } }; for ^3 { my $c := $_ * 2; @f.push: { $c ~ "a" }; r($c) }; (@f.map({ $_() })).gist }, '(3b 0a 2a 4a)',
    'sub r(x) { }; my @f; if 1 { my $c = 3; r($c); @f.push: { $c ~ "b" } }; for ^3 { my $c := $_ * 2; @f.push: { $c ~ "a" }; r($c) }';
is do { sub r(\x) { }; my @a = 1,2,3; my @f; if 1 { my $c = 3; r($c); @f.push: { $c ~ "b" } }; for ^3 { my $c := @a[$_]; @f.push: { $c ~ "a" }; r($c) }; @a[0] = 9; (@f.map({ $_() })).gist }, '(3b 9a 2a 3a)',
    'sub r(x) { }; my @a = 1,2,3; my @f; if 1 { my $c = 3; r($c); @f.push: { $c ~ "b" } }; for ^3 { my $c := @a[$_]; @f.push: { $c ~ "a" }; r($c) }; @a[0] = 9';
is do { sub r(\x) { }; my @a = 1,2,3; my @f; my $c = 0; @f.push: { $c }; for ^3 { my $c := @a[$_]; @f.push: { $c ~ "a" }; r($c) }; r($c); $c = 4; (@f.map({ $_() })).gist }, '(4 1a 2a 3a)',
    'sub r(x) { }; my @a = 1,2,3; my @f; my $c = 0; @f.push: { $c }; for ^3 { my $c := @a[$_]; @f.push: { $c ~ "a" }; r($c) }; r($c); $c = 4';
