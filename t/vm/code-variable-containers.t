use Test;

plan 174;

# A variable `&c` is a container for code: what binds, loops over, lists, pairs
# or captures it, or takes it as an argument, shares that container (#26004).

is do { my class A { has &.c is rw = { 1 } }; my $a = A.new; sub f(\x) { x = { 6 } }; f($a.c); ($a.c.()).gist }, '6',
    'class A { has &.c is rw = { 1 } }; my $a = A.new; sub f(x) { x = { 6 } }; f($a.c)';
is do { my &*c = { 1 }; sub f(\x) { x = { 6 } }; f(&*c); (&*c()).gist }, '6',
    'my &*c = { 1 }; sub f(x) { x = { 6 } }; f(&*c)';
is do { my &c = { 1 }; for &c { $_ = { 8 } }; (c()).gist }, '8',
    'my &c = { 1 }; for &c { $_ = { 8 } }';
is do { my &c = { 1 }; my $f = { f(&c) }; sub f(\x) { x = { 6 } }; $f(); (c()).gist }, '6',
    'my &c = { 1 }; my $f = { f(&c) }; sub f(x) { x = { 6 } }; $f()';
is do { my &c = { 1 }; my \r := &c; r = { 6 }; (c()).gist }, '6',
    'my &c = { 1 }; my r := &c; r = { 6 }';
is do { my &c = { 1 }; my \r = &c; r = { 6 }; (c()).gist }, '6',
    'my &c = { 1 }; my r = &c; r = { 6 }';
is do { my &c = { 1 }; sub f($x is rw) { $x = { 9 } }; f(&c); (c()).gist }, '9',
    'my &c = { 1 }; sub f($x is rw) { $x = { 9 } }; f(&c)';
is do { my &c = { 1 }; sub f(\x) { x = 6 }; try f(&c); ($!.message).gist }, 'Type check failed in assignment to &c; expected Callable but got Int (6)',
    'my &c = { 1 }; sub f(x) { x = 6 }; try f(&c)';
is do { my &c = { 1 }; sub f(\x) { x = Nil }; f(&c); (&c.raku).gist }, 'Callable',
    'my &c = { 1 }; sub f(x) { x = Nil }; f(&c)';
is do { my &c = { 1 }; sub f(\x) { x = { 5 } }; f(&c); (c()).gist }, '5',
    'my &c = { 1 }; sub f(x) { x = { 5 } }; f(&c)';
is do { my &dflt is default({ 3 }) = { 1 }; sub f(\x) { x = Nil }; f(&dflt); (dflt()).gist }, '3',
    'my &dflt is default({ 3 }) = { 1 }; sub f(x) { x = Nil }; f(&dflt)';
is do { my &c of Int = sub (--> Int) { 1 }; sub f(\x) { x = { 6 } }; try f(&c); ($!.^name).gist }, 'X::TypeCheck::Assignment',
    'my &c of Int = sub (--> Int) { 1 }; sub f(x) { x = { 6 } }; try f(&c)';
is do { my &c; sub f(\x) { x = { 6 } }; f(&c); (c()).gist }, '6',
    'my &c; sub f(x) { x = { 6 } }; f(&c)';
is do { my Callable $c = { 1 }; sub f($x is rw) { $x = 6 }; try f($c); ($!.message).gist }, 'Type check failed in assignment to $c; expected Callable but got Int (6)',
    'my Callable $c = { 1 }; sub f($x is rw) { $x = 6 }; try f($c)';
is do { my Callable $c = { 1 }; sub f(\x) { x = 6 }; try f($c); ($!.message).gist }, 'Type check failed in assignment to $c; expected Callable but got Int (6)',
    'my Callable $c = { 1 }; sub f(x) { x = 6 }; try f($c)';
is do { our &pkg = { 1 }; sub f(\x) { x = { 6 } }; f(&pkg); (pkg()).gist }, '6',
    'our &pkg = { 1 }; sub f(x) { x = { 6 } }; f(&pkg)';
is do { sub h(&c is copy) { f2(&c); c() }; sub f2(\x) { x = { 4 } }; ((try h({ 1 })) // $!.^name).gist }, '4',
    'sub h(&c is copy) { f2(&c); c() }; sub f2(x) { x = { 4 } }';
is do { sub h(&c) { f2(&c); c() }; sub f2(\x) { x = { 4 } }; ((try h({ 1 })) // $!.^name).gist }, 'X::Assignment::RO',
    'sub h(&c) { f2(&c); c() }; sub f2(x) { x = { 4 } }';
is do { my &c = { 1 }; my &d; &d := &c; &d = { 2 }; (c()).gist }, '2',
    'my &c = { 1 }; my &d; &d := &c; &d = { 2 }';
is do { my &c = { 1 }; my &d := &c; &c = { 2 }; (d()).gist }, '2',
    'my &c = { 1 }; my &d := &c; &c = { 2 }';
is do { my &c = { 1 }; my &d = &c; &d = { 2 }; (c()).gist }, '1',
    'my &c = { 1 }; my &d = &c; &d = { 2 }';
is do { my &c = { 1 }; my &d := &c; my &e := &d; &e = { 2 }; join("", (c(), d(),).map(*.gist)) }, '22',
    'my &c = { 1 }; my &d := &c; my &e := &d; &e = { 2 }';
is do { my &c = { 1 }; my &d := &c; &d := { 2 }; join("", (c(), d(),).map(*.gist)) }, '12',
    'my &c = { 1 }; my &d := &c; &d := { 2 }';
is do { sub gs { 1 }; my &d := &gs; my $e = (try { &d = { 2 }; 1 }) // $!.^name; join("", ($e, d(), gs(),).map(*.gist)) }, 'X::Assignment::RO11',
    'sub gs { 1 }; my &d := &gs; my $e = (try { &d = { 2 }; 1 }) // $!.^name';
is do { my &c = { 1 }; my &d := &c; my $e = (try { &d = 5; 1 }) // $!.^name; join("", ($e, c(),).map(*.gist)) }, 'X::TypeCheck::Assignment1',
    'my &c = { 1 }; my &d := &c; my $e = (try { &d = 5; 1 }) // $!.^name';
is do { my &c = { 1 }; for &c { $_ = { 5 } }; (c()).gist }, '5',
    'my &c = { 1 }; for &c { $_ = { 5 } }';
is do { my &c = { 1 }; for &c -> $x is rw { $x = { 5 } }; (c()).gist }, '5',
    'my &c = { 1 }; for &c -> $x is rw { $x = { 5 } }';
is do { my &c = { 1 }; for &c <-> $x { $x = { 5 } }; (c()).gist }, '5',
    'my &c = { 1 }; for &c <-> $x { $x = { 5 } }';
is do { my &c = { 1 }; for &c -> \x { x = { 5 } }; (c()).gist }, '5',
    'my &c = { 1 }; for &c -> x { x = { 5 } }';
is do { my &c = { 1 }; my &e = { 2 }; for &c, &e { $_ = { 5 } }; join("", (c(), e(),).map(*.gist)) }, '55',
    'my &c = { 1 }; my &e = { 2 }; for &c, &e { $_ = { 5 } }';
is do { my &c = { 1 }; my &e = { 2 }; for (&c, &e) { $_ = { 5 } }; join("", (c(), e(),).map(*.gist)) }, '55',
    'my &c = { 1 }; my &e = { 2 }; for (&c, &e) { $_ = { 5 } }';
is do { my &c = { 1 }; given &c { $_ = { 5 } }; (c()).gist }, '5',
    'my &c = { 1 }; given &c { $_ = { 5 } }';
is do { my &c = { 1 }; with &c { $_ = { 5 } }; (c()).gist }, '5',
    'my &c = { 1 }; with &c { $_ = { 5 } }';
is do { my &c = { 1 }; my $f = { for &c { $_ = { 5 } } }; $f(); (c()).gist }, '5',
    'my &c = { 1 }; my $f = { for &c { $_ = { 5 } } }; $f()';
is do { my &c = { 1 }; my @a := (&c, 1); @a[0] = { 6 }; (c()).gist }, '6',
    'my &c = { 1 }; my @a := (&c, 1); @a[0] = { 6 }';
is do { my &c = { 1 }; my $p = "a" => &c; $p.value = { 6 }; (c()).gist }, '6',
    'my &c = { 1 }; my $p = "a" => &c; $p.value = { 6 }';
is do { my &c = { 1 }; (&c, my $q) = { 6 }, 2; (c()).gist }, '6',
    'my &c = { 1 }; (&c, my $q) = { 6 }, 2';
is do { my &c = { 1 }; ((for &c { $_() })).gist }, '(1)',
    'my &c = { 1 }';
is do { my &c; for &c { $_ = { 5 } }; (c()).gist }, '5',
    'my &c; for &c { $_ = { 5 } }';
is do { my &c = { 1 }; my $r := &c; my $e = (try { $r = 7; 1 }) // $!.^name; join("", ($e, c(),).map(*.gist)) }, 'X::TypeCheck::Assignment1',
    'my &c = { 1 }; my $r := &c; my $e = (try { $r = 7; 1 }) // $!.^name';
is do { my &c = { 1 }; my $r := &c; &c = { 8 }; ($r()).gist }, '8',
    'my &c = { 1 }; my $r := &c; &c = { 8 }';
is do { my &c = { 1 }; my \r = &c; my $e = (try { r = 6; 1 }) // $!.^name; join("", ($e, c(),).map(*.gist)) }, 'X::TypeCheck::Assignment1',
    'my &c = { 1 }; my r = &c; my $e = (try { r = 6; 1 }) // $!.^name';
is do { my &c = { 1 }; my $f = { my $r := &c; $r = { 6 } }; $f(); (c()).gist }, '6',
    'my &c = { 1 }; my $f = { my $r := &c; $r = { 6 } }; $f()';
is do { my &c = { 1 }; sub g { my $r := &c; $r = { 6 } }; g(); (c()).gist }, '6',
    'my &c = { 1 }; sub g { my $r := &c; $r = { 6 } }; g()';
is do { my &c = { 1 }; my $r := &c; my $q := $r; $q = { 4 }; join("", (c(), $r(),).map(*.gist)) }, '44',
    'my &c = { 1 }; my $r := &c; my $q := $r; $q = { 4 }';
is do { my &c = { 1 }; my $r := &c; $r := { 5 }; join("", (c(), $r(),).map(*.gist)) }, '15',
    'my &c = { 1 }; my $r := &c; $r := { 5 }';
is do { my &c = { 1 }; my $r; $r := &c; $r = { 5 }; (c()).gist }, '5',
    'my &c = { 1 }; my $r; $r := &c; $r = { 5 }';
is do { my &c = { 1 }; ((my $r := &c).()).gist }, '1',
    'my &c = { 1 }';
is do { my &c = { 1 }; my &d := &c; &d = { 2 }; (c()).gist }, '2',
    'my &c = { 1 }; my &d := &c; &d = { 2 }';
is do { my &c = -> $n { $n < 1 ?? 0 !! $n + c($n - 1) }; my $r := &c; ($r(4)).gist }, '10',
    'my &c = -> $n { $n < 1 ?? 0 !! $n + c($n - 1) }; my $r := &c';
is do { multi mm(Int $) { 1 }; multi mm(Str $) { 2 }; my $r := &mm; join("", ($r("a"), $r(1),).map(*.gist)) }, '21',
    'multi mm(Int $) { 1 }; multi mm(Str $) { 2 }; my $r := &mm';
is do { my $out; for 1, 2 { my $x = $_; my &c = { $x }; my $r := &c; $r = { $x + 10 }; $out = (c()) }; ($out).gist }, '12',
    'my $out; for 1, 2 { my $x = $_; my &c = { $x }; my $r := &c; $r = { $x + 10 }; $out = (c()) }';
is do { my @r; for 1, 2 { my $x = $_; my &c = { $x }; my \r = &c; @r.push(r) }; (@r.map({ .() })).gist }, '(1 2)',
    'my @r; for 1, 2 { my $x = $_; my &c = { $x }; my r = &c; @r.push(r) }';
is do { my &c = { 1 }; my $r := &c; join("", ($r =:= &c, &c =:= $r,).map(*.gist)) }, 'TrueTrue',
    'my &c = { 1 }; my $r := &c';
is do { state &c = { 1 }; my $r := &c; $r = { 2 }; (c()).gist }, '2',
    'state &c = { 1 }; my $r := &c; $r = { 2 }';
is do { my class A { has &.c is rw = { 1 }; method m { my $r := &!c; $r = { 5 }; &!c() } }; (A.new.m).gist }, '5',
    'class A { has &.c is rw = { 1 }; method m { my $r := &!c; $r = { 5 }; &!c() } }';
is do { my &c = { 1 }; my @a := (&c, 1); &c = { 5 }; (@a[0]()).gist }, '5',
    'my &c = { 1 }; my @a := (&c, 1); &c = { 5 }';
is do { my &c = { 1 }; my @a = &c, 1; &c = { 5 }; (@a[0]()).gist }, '1',
    'my &c = { 1 }; my @a = &c, 1; &c = { 5 }';
is do { my &c = { 1 }; my @a = [&c]; &c = { 5 }; (@a[0]()).gist }, '1',
    'my &c = { 1 }; my @a = [&c]; &c = { 5 }';
is do { my &c = { 1 }; my $l = (&c, 1); join("", ($l[0].^name, $l.elems, $l.raku.chars > 5,).map(*.gist)) }, 'Block2True',
    'my &c = { 1 }; my $l = (&c, 1)';
is do { my &c = { 1 }; my &d = { 2 }; my @r = (&c, &d).map({ .() }); (@r).gist }, '[1 2]',
    'my &c = { 1 }; my &d = { 2 }; my @r = (&c, &d).map({ .() })';
is do { my &c = { 1 }; my &d = { 2 }; join("", ((&c, &d).grep(Callable).elems, (&c, &d).first(* ~~ Code) ~~ Block,).map(*.gist)) }, '2True',
    'my &c = { 1 }; my &d = { 2 }';
is do { my &c = *+1; my &d = *+2; join("", (([o] &c, &d)(1),).map(*.gist)) }, '4',
    'my &c = *+1; my &d = *+2';
is do { my %h = a => &(-> { 1 }); (%h<a>()).gist }, '1',
    'my %h = a => &(-> { 1 })';
is do { my &c = { 1 }; my %h = a => &c; &c = { 5 }; (%h<a>()).gist }, '1',
    'my &c = { 1 }; my %h = a => &c; &c = { 5 }';
is do { my &c = { 1 }; my %h = :&c; %h<c> = { 5 }; (c()).gist }, '1',
    'my &c = { 1 }; my %h = :&c; %h<c> = { 5 }';
is do { my &c = { 1 }; my $p = :&c; $p.value = { 5 }; (c()).gist }, '5',
    'my &c = { 1 }; my $p = :&c; $p.value = { 5 }';
is do { my &c = { 1 }; my $p = (:&c); join("", ($p.key, $p.value.(),).map(*.gist)) }, 'c1',
    'my &c = { 1 }; my $p = (:&c)';
is do { sub f(:&c) { c() }; my &c = { 1 }; join("", (f(:&c), f(c => &c),).map(*.gist)) }, '11',
    'sub f(:&c) { c() }; my &c = { 1 }';
is do { my &c = { 1 }; join("", ((&c, &c)[0] === &c, (&c, 1)[0] =:= &c,).map(*.gist)) }, 'TrueTrue',
    'my &c = { 1 }';
is do { my &c = { 1 }; my ($x, $y) = &c, 2; $x = 3; (c()).gist }, '1',
    'my &c = { 1 }; my ($x, $y) = &c, 2; $x = 3';
is do { my &c = { 1 }; my @s; @s.push(&c); &c = { 2 }; (@s[0]()).gist }, '1',
    'my &c = { 1 }; my @s; @s.push(&c); &c = { 2 }';
is do { my &c = { 1 }; sub g(*@x) { @x[0]() }; join("", (g(&c, 2),).map(*.gist)) }, '1',
    'my &c = { 1 }; sub g(*@x) { @x[0]() }';
is do { my &c = { 1 }; sub g(*@x) { @x[0] = { 4 } }; g(&c, 2); (c()).gist }, '1',
    'my &c = { 1 }; sub g(*@x) { @x[0] = { 4 } }; g(&c, 2)';
is do { my &c = { 1 }; my $x = (&c); ($x()).gist }, '1',
    'my &c = { 1 }; my $x = (&c)';
is do { my &c = { 1 }; ((&c,)>>.()).gist }, '(1)',
    'my &c = { 1 }';
is do { my &c = { 1 }; my @a := (&c, 1); my $e = (try { @a[0] = 5; 1 }) // $!.^name; join("", ($e, c(),).map(*.gist)) }, 'X::TypeCheck::Assignment1',
    'my &c = { 1 }; my @a := (&c, 1); my $e = (try { @a[0] = 5; 1 }) // $!.^name';
is do { my &c = { 1 }; my $p = a => &c; my $e = (try { $p.value = 5; 1 }) // $!.^name; join("", ($e, c(),).map(*.gist)) }, 'X::TypeCheck::Assignment1',
    'my &c = { 1 }; my $p = a => &c; my $e = (try { $p.value = 5; 1 }) // $!.^name';
is do { my sub z { 1 }; my &c = &z; my $r := &c; $r = { 2 }; join("", (c(), z(),).map(*.gist)) }, '21',
    'my sub z { 1 }; my &c = &z; my $r := &c; $r = { 2 }';
is do { my &c = -> $x { $x * 2 }; join("", ((1, 2).map(&c), (3, 4)>>.&c,).map(*.gist)) }, '(2 4)(6 8)',
    'my &c = -> $x { $x * 2 }';
is do { my &c = { 1 }; start { c() }; await start { my $r := &c; $r = { 3 } }; (c()).gist }, '3',
    'my &c = { 1 }; start { c() }; await start { my $r := &c; $r = { 3 } }';
is do { my &c = { $_ * 2 }; join("", (map(&c, (1, 2)), sort({ $^a <=> $^b }, (2, 1)),).map(*.gist)) }, '(2 4)(1 2)',
    'my &c = { $_ * 2 }';
is do { my &c = { 1 }; my $f = { my @l := (&c, 2); @l[0] = { 6 } }; $f(); (c()).gist }, '6',
    'my &c = { 1 }; my $f = { my @l := (&c, 2); @l[0] = { 6 } }; $f()';
is do { my &c = { 1 }; my $f = { given &c { $_ = { 6 } } }; $f(); (c()).gist }, '6',
    'my &c = { 1 }; my $f = { given &c { $_ = { 6 } } }; $f()';
is do { my &c = { 1 }; my $f = { with &c { $_ = { 6 } } }; $f(); (c()).gist }, '6',
    'my &c = { 1 }; my $f = { with &c { $_ = { 6 } } }; $f()';
is do { my &c = { 1 }; my $f = { my $p = a => &c; $p.value = { 6 } }; $f(); (c()).gist }, '6',
    'my &c = { 1 }; my $f = { my $p = a => &c; $p.value = { 6 } }; $f()';
is do { my &c = { 1 }; sub g { given &c { $_ = { 6 } } }; g(); (c()).gist }, '6',
    'my &c = { 1 }; sub g { given &c { $_ = { 6 } } }; g()';
is do { my &c = { 1 }; sub g { for &c { $_ = { 6 } } }; g(); (c()).gist }, '6',
    'my &c = { 1 }; sub g { for &c { $_ = { 6 } } }; g()';
is do { my &c = { 1 }; sub g { (&c, 1) }; g()[0] = { 6 }; (c()).gist }, '6',
    'my &c = { 1 }; sub g { (&c, 1) }; g()[0] = { 6 }';
is do { my @s; for 1..3 -> $n { my &c = { $n }; @s.push({ my $r := &c; my $o = $r(); $r = { $o + 10 }; c() }) }; (@s.map({ .() })).gist }, '(11 12 13)',
    'my @s; for 1..3 -> $n { my &c = { $n }; @s.push({ my $r := &c; my $o = $r(); $r = { $o + 10 }; c() }) }';
is do { my @s; for 1..3 -> $n { my &c = { $n }; @s.push({ &c = { $n + 10 }; c() }) }; join("", (@s.map({ .() }), @s.map({ .() }),).map(*.gist)) }, '(11 12 13)(11 12 13)',
    'my @s; for 1..3 -> $n { my &c = { $n }; @s.push({ &c = { $n + 10 }; c() }) }';
is do { my &c = { 1 }; given &c -> $x is rw { $x = { 6 } }; (c()).gist }, '6',
    'my &c = { 1 }; given &c -> $x is rw { $x = { 6 } }';
is do { my &c = { 1 }; given &c -> \x { x = { 6 } }; (c()).gist }, '6',
    'my &c = { 1 }; given &c -> x { x = { 6 } }';
is do { my &c = { 1 }; given &c -> $x is copy { $x = { 6 } }; (c()).gist }, '1',
    'my &c = { 1 }; given &c -> $x is copy { $x = { 6 } }';
is do { my &c = { 1 }; $_ = { 6 } given &c; (c()).gist }, '6',
    'my &c = { 1 }; $_ = { 6 } given &c';
is do { my &c = { 1 }; $_ = { 6 } for &c; (c()).gist }, '6',
    'my &c = { 1 }; $_ = { 6 } for &c';
is do { my &c = { 1 }; $_ = { 6 } with &c; (c()).gist }, '6',
    'my &c = { 1 }; $_ = { 6 } with &c';
is do { my &c = { 1 }; given (&c) { $_ = { 6 } }; (c()).gist }, '6',
    'my &c = { 1 }; given (&c) { $_ = { 6 } }';
is do { my &c = { 1 }; my $r = &c; ($r =:= &c).gist }, 'False',
    'my &c = { 1 }; my $r = &c';
is do { my &c = { 1 }; my \r := &c; (r =:= &c).gist }, 'True',
    'my &c = { 1 }; my r := &c';
is do { my &c = { 1 }; my &d = &c; join("", (&d =:= &c, &d === &c,).map(*.gist)) }, 'FalseTrue',
    'my &c = { 1 }; my &d = &c';
is do { sub a { 1 }; join("", (&a =:= &a, &a === &a,).map(*.gist)) }, 'TrueTrue',
    'sub a { 1 }';
is do { sub a { 1 }; join("", ((&a, 1)[0] =:= &a,).map(*.gist)) }, 'True',
    'sub a { 1 }';
is do { my &c := { 1 }; (&c =:= &c).gist }, 'True',
    'my &c := { 1 }';
is do { my &nine is default(-> { 9 }) = { 1 }; my $r := &nine; $r = Nil; (nine()).gist }, '9',
    'my &nine is default(-> { 9 }) = { 1 }; my $r := &nine; $r = Nil';
is do { my &c = { 1 }; my $r := &c; $r = Nil; (&c.raku).gist }, 'Callable',
    'my &c = { 1 }; my $r := &c; $r = Nil';
is do { my &c = { 1 }; given &c { $_ = Nil }; (&c.raku).gist }, 'Callable',
    'my &c = { 1 }; given &c { $_ = Nil }';
is do { my &c = { 1 }; for &c { $_ = Nil }; (&c.raku).gist }, 'Callable',
    'my &c = { 1 }; for &c { $_ = Nil }';
is do { my &c = { 1 }; my $r := &c; $r does role { method zz { 5 } }; (&c.zz).gist }, '5',
    'my &c = { 1 }; my $r := &c; $r does role { method zz { 5 } }';
is do { sub o(&f, &g) { my $l := (&f, &g); $l[0]() ~ $l[1]() }; join("", (o({ 1 }, { 2 }),).map(*.gist)) }, '12',
    'sub o(&f, &g) { my $l := (&f, &g); $l[0]() ~ $l[1]() }';
is do { sub o(&f) { given &f { .() } }; (o({ 1 })).gist }, '1',
    'sub o(&f) { given &f { .() } }';
is do { sub o(&f) { for &f { return .() } }; (o({ 1 })).gist }, '1',
    'sub o(&f) { for &f { return .() } }';
is do { sub o(&f?) { given &f { .defined } }; (o()).gist }, 'False',
    'sub o(&f?) { given &f { .defined } }';
is do { multi t(&f) { f() }; multi t($x) { "s" }; my &c = { 1 }; join("", (t(&c), (&c,).map(&t),).map(*.gist)) }, '1(1)',
    'multi t(&f) { f() }; multi t($x) { "s" }; my &c = { 1 }';
is do { sub t(\x, \y) { x =:= y }; my &c = { 1 }; my &d := &c; join("", (t(&c, &d),).map(*.gist)) }, 'True',
    'sub t(x, y) { x =:= y }; my &c = { 1 }; my &d := &c';
is do { sub t(\x, \y) { x =:= y }; my &c = { 1 }; my &d := &c; join("", (t(&d, &d), &c =:= &d,).map(*.gist)) }, 'TrueTrue',
    'sub t(x, y) { x =:= y }; my &c = { 1 }; my &d := &c';
is do { sub t(\x, \y) { x =:= y }; my &c = { 1 }; my &d = &c; join("", (t(&c, &d), &c =:= &d,).map(*.gist)) }, 'FalseFalse',
    'sub t(x, y) { x =:= y }; my &c = { 1 }; my &d = &c';
is do { sub r(\x) { x = { 7 } }; my &c = { 1 }; my $f = { c() }; r(&c); ($f()).gist }, '7',
    'sub r(x) { x = { 7 } }; my &c = { 1 }; my $f = { c() }; r(&c)';
is do { my &c = { 1 }; my &d := &c; &c = { 4 }; join("", (c(), d(),).map(*.gist)) }, '44',
    'my &c = { 1 }; my &d := &c; &c = { 4 }';
is do { sub r(\x) { x = { 7 } }; my &c = { 1 }; my &d := &c; r(&d); join("", (c(), d(),).map(*.gist)) }, '77',
    'sub r(x) { x = { 7 } }; my &c = { 1 }; my &d := &c; r(&d)';
is do { my &d := { 1 }; (&d =:= &d).gist }, 'True',
    'my &d := { 1 }';
is do { my &c = { 1 }; my &e = { 1 }; (&c =:= &e).gist }, 'False',
    'my &c = { 1 }; my &e = { 1 }';
is do { sub r(\x) { x = { 7 } }; sub q(&p) { my $f = { p() }; r(&p); $f() }; ((try q({ 1 })) // $!.^name).gist }, 'X::Assignment::RO',
    'sub r(x) { x = { 7 } }; sub q(&p) { my $f = { p() }; r(&p); $f() }';
is do { sub r(\x) { x = { 7 } }; sub q(&p is copy) { my $f = { p() }; r(&p); $f() }; (q({ 1 })).gist }, '7',
    'sub r(x) { x = { 7 } }; sub q(&p is copy) { my $f = { p() }; r(&p); $f() }';
is do { sub r(\x) { x = { 7 } }; sub q(&p is raw) { my $f = { p() }; r(&p); $f() }; my &k = { 1 }; join("", (q(&k), k(),).map(*.gist)) }, '77',
    'sub r(x) { x = { 7 } }; sub q(&p is raw) { my $f = { p() }; r(&p); $f() }; my &k = { 1 }';
is do { sub r($x is rw) { $x = { 7 } }; my &c = { 1 }; my $f = { c() }; join("", ((try { r(&c); 1 }) // $!.^name, $f(),).map(*.gist)) }, '17',
    'sub r($x is rw) { $x = { 7 } }; my &c = { 1 }; my $f = { c() }';
is do { sub r($x is raw) { $x = { 7 } }; my &c = { 1 }; my $f = -> { &c }; r(&c); ($f()()).gist }, '7',
    'sub r($x is raw) { $x = { 7 } }; my &c = { 1 }; my $f = -> { &c }; r(&c)';
is do { sub r(\x) { x = { 7 } }; my &c = { 1 }; my $f = { r(&c) }; $f(); (c()).gist }, '7',
    'sub r(x) { x = { 7 } }; my &c = { 1 }; my $f = { r(&c) }; $f()';
is do { sub r(\x) { x = { 7 } }; my &c = { 1 }; my $f = { my $g = { r(&c) }; $g() }; my $h = { c() }; $f(); ($h()).gist }, '7',
    'sub r(x) { x = { 7 } }; my &c = { 1 }; my $f = { my $g = { r(&c) }; $g() }; my $h = { c() }; $f()';
is do { sub r(\x) { x = { 7 } }; my @f; for 1..2 -> $i { my &c = { $i }; @f.push({ c() }); r(&c) if $i == 1 }; (@f.map({ $_() })).gist }, '(7 2)',
    'sub r(x) { x = { 7 } }; my @f; for 1..2 -> $i { my &c = { $i }; @f.push({ c() }); r(&c) if $i == 1 }';
is do { my class R { method w(\x) { x = { 7 } } }; my &c = { 1 }; my $f = { c() }; R.w(&c); ($f()).gist }, '7',
    'class R { method w(x) { x = { 7 } } }; my &c = { 1 }; my $f = { c() }; R.w(&c)';
is do { my &w = sub (\x) { x = { 7 } }; my &c = { 1 }; my $f = { c() }; w(&c); ($f()).gist }, '7',
    'my &w = sub (x) { x = { 7 } }; my &c = { 1 }; my $f = { c() }; w(&c)';
is do { sub r(:$n is raw) { $n = { 7 } }; my &c = { 1 }; my $f = { c() }; r(n => &c); ($f()).gist }, '7',
    'sub r(:$n is raw) { $n = { 7 } }; my &c = { 1 }; my $f = { c() }; r(n => &c)';
is do { sub q(&p) { sub (\x) { x = { 7 } }(&p) }; ((try q({ 1 })) // $!.message).gist }, 'Cannot modify an immutable Block (-> ;; $_? is raw = O...)',
    'sub q(&p) { sub (x) { x = { 7 } }(&p) }';
is do { sub q(&p) { my $f = { sub (\x) { x = { 7 } }(&p) }; $f() }; ((try { q({ 1 }).() }) // $!.message).gist }, 'Cannot modify an immutable Block (-> ;; $_? is raw = O...)',
    'sub q(&p) { my $f = { sub (x) { x = { 7 } }(&p) }; $f() }';
is do { sub q(&p) { my $x := &p; $x = { 7 }; p() }; ((try q({ 1 })) // $!.message).gist }, 'Cannot assign to an immutable value',
    'sub q(&p) { my $x := &p; $x = { 7 }; p() }';
is do { sub q(&p) { my &p2 = &p; p2() }; (q({ 3 })).gist }, '3',
    'sub q(&p) { my &p2 = &p; p2() }';
is do { sub q(&p) { (&p, &p).map({ $_() }) }; (q({ 3 })).gist }, '(3 3)',
    'sub q(&p) { (&p, &p).map({ $_() }) }';
is do { sub q(&p) { [&p][0]() }; (q({ 3 })).gist }, '3',
    'sub q(&p) { [&p][0]() }';
is do { sub q(&p) { my $l = (1,2).map(&p); $l }; (q({ $_ * 2 })).gist }, '(2 4)',
    'sub q(&p) { my $l = (1,2).map(&p); $l }';
is do { sub q(&p) { @(3,1,2).sort(&p) }; (q({ $^a <=> $^b })).gist }, '(1 2 3)',
    'sub q(&p) { @(3,1,2).sort(&p) }';
is do { sub z(&p) { p() }; sub q(&p) { my $g = { z(&p) }; $g() }; (q({ 3 })).gist }, '3',
    'sub z(&p) { p() }; sub q(&p) { my $g = { z(&p) }; $g() }';
is do { sub q(&p) { { my &p = { 5 }; sub (\x) { x = { 7 } }(&p); p() } }; (q({ 3 })).gist }, '7',
    'sub q(&p) { { my &p = { 5 }; sub (x) { x = { 7 } }(&p); p() } }';
is do { sub q(&p) { my $f = { my &p = { 5 }; sub (\x) { x = { 7 } }(&p); p() }; $f() }; (q({ 3 })).gist }, '7',
    'sub q(&p) { my $f = { my &p = { 5 }; sub (x) { x = { 7 } }(&p); p() }; $f() }';
is do { sub r(\x) { x = 7 }; my @f; for 1..2 -> $i { my $c = $i; @f.push({ $c }); r($c) if $i == 1 }; (@f.map({ $_() })).gist }, '(7 2)',
    'sub r(x) { x = 7 }; my @f; for 1..2 -> $i { my $c = $i; @f.push({ $c }); r($c) if $i == 1 }';
is do { sub r(\x) { x = { 7 } }; my @f; for 1..2 -> $i { my &c = { $i }; @f.push({ c() }); r(&c) }; (@f.map({ $_() })).gist }, '(7 7)',
    'sub r(x) { x = { 7 } }; my @f; for 1..2 -> $i { my &c = { $i }; @f.push({ c() }); r(&c) }';
is do { sub r(\x) { x = { 7 } }; my $f; for 1..1 -> $i { my &c = { 1 }; $f = { c() }; r(&c) }; ($f()).gist }, '7',
    'sub r(x) { x = { 7 } }; my $f; for 1..1 -> $i { my &c = { 1 }; $f = { c() }; r(&c) }';
is do { sub r(\x) { x = { 7 } }; my $f; { my &c = { 1 }; $f = { c() }; r(&c) }; ($f()).gist }, '7',
    'sub r(x) { x = { 7 } }; my $f; { my &c = { 1 }; $f = { c() }; r(&c) }';
is do { sub r(\x) { x = { 7 } }; my $f; if 1 { my &c = { 1 }; $f = { c() }; r(&c) }; ($f()).gist }, '7',
    'sub r(x) { x = { 7 } }; my $f; if 1 { my &c = { 1 }; $f = { c() }; r(&c) }';
is do { sub r(\x) { x = { 7 } }; sub k { my &c = { 1 }; my $f = { c() }; r(&c); $f }; (k()()).gist }, '7',
    'sub r(x) { x = { 7 } }; sub k { my &c = { 1 }; my $f = { c() }; r(&c); $f }';
is do { my $f; for 1..1 -> $i { my &c = { 1 }; $f = { c() }; &c = { 7 } }; ($f()).gist }, '7',
    'my $f; for 1..1 -> $i { my &c = { 1 }; $f = { c() }; &c = { 7 } }';
is do { my @f; for 1..2 -> $i { my &c = { $i }; @f.push({ c() }); &c = { 7 } if $i == 1 }; (@f.map({ $_() })).gist }, '(7 2)',
    'my @f; for 1..2 -> $i { my &c = { $i }; @f.push({ c() }); &c = { 7 } if $i == 1 }';
is do { sub r(:$n is raw) { $n = { 7 } }; my $c = 1; r(n => $c); ($c ~~ Code).gist }, 'True',
    'sub r(:$n is raw) { $n = { 7 } }; my $c = 1; r(n => $c)';
is do { sub r(:$n is raw) { $n = { 7 } }; my &c = { 1 }; r(n => &c); (c()).gist }, '7',
    'sub r(:$n is raw) { $n = { 7 } }; my &c = { 1 }; r(n => &c)';
is do { sub r(:$n is raw) { $n = { 7 } }; my &c = { 1 }; r(:n(&c)); (c()).gist }, '7',
    'sub r(:$n is raw) { $n = { 7 } }; my &c = { 1 }; r(:n(&c))';
is do { sub r(:&n) { n() }; my &n = { 1 }; join("", (r(:&n), r(n => &n),).map(*.gist)) }, '11',
    'sub r(:&n) { n() }; my &n = { 1 }';
is do { sub r(:&n) { n() }; my &c = { 1 }; join("", (r(n => &c), r(:n(&c)),).map(*.gist)) }, '11',
    'sub r(:&n) { n() }; my &c = { 1 }';
is do { sub r(:&n is copy) { &n = { 2 }; n() }; my &c = { 1 }; join("", (r(n => &c), c(),).map(*.gist)) }, '21',
    'sub r(:&n is copy) { &n = { 2 }; n() }; my &c = { 1 }';
is do { sub r(:&n is raw) { &n = { 2 }; n() }; my &c = { 1 }; join("", (r(n => &c), c(),).map(*.gist)) }, '22',
    'sub r(:&n is raw) { &n = { 2 }; n() }; my &c = { 1 }';
is do { sub r(:$n) { $n() }; my &c = { 1 }; (r(n => &c)).gist }, '1',
    'sub r(:$n) { $n() }; my &c = { 1 }';
is do { sub r(*%h) { %h<n>() }; my &c = { 1 }; (r(n => &c)).gist }, '1',
    'sub r(*%h) { %h<n>() }; my &c = { 1 }';
is do { sub r(*%h) { %h<n> = { 3 } }; my &c = { 1 }; r(n => &c); (c()).gist }, '3',
    'sub r(*%h) { %h<n> = { 3 } }; my &c = { 1 }; r(n => &c)';
is do { my class A { method r(:$n is raw) { $n = { 2 } } }; my &c = { 1 }; A.r(n => &c); (c()).gist }, '2',
    'class A { method r(:$n is raw) { $n = { 2 } } }; my &c = { 1 }; A.r(n => &c)';
is do { my class A { has $.n }; my &c = { 1 }; my $a = A.new(n => &c); &c = { 2 }; ($a.n.()).gist }, '1',
    'class A { has $.n }; my &c = { 1 }; my $a = A.new(n => &c); &c = { 2 }';
is do { my class A { has &.n }; my &c = { 1 }; my $a = A.new(n => &c); &c = { 2 }; ($a.n.()).gist }, '1',
    'class A { has &.n }; my &c = { 1 }; my $a = A.new(n => &c); &c = { 2 }';
is do { sub r(:$n is raw, :$m) { $n = { 2 }; $m }; my &c = { 1 }; join("", (r(n => &c, m => c()), c(),).map(*.gist)) }, '12',
    'sub r(:$n is raw, :$m) { $n = { 2 }; $m }; my &c = { 1 }';
is do { sub r(:$n is raw, :$m) { $n() }; my &c = { 1 }; join("", (r(n => &c, m => (&c = { 5 })), c(),).map(*.gist)) }, '55',
    'sub r(:$n is raw, :$m) { $n() }; my &c = { 1 }';
is do { sub r($p, :&by) { by($p) }; my &c = { $_ * 2 }; join("", (r(3, by => &c),).map(*.gist)) }, '6',
    'sub r($p, :&by) { by($p) }; my &c = { $_ * 2 }';
is do { my &c = { -$_ }; ((1,3,2).sort(:by(&c)) // 0).gist }, '(1 2 3)',
    'my &c = { -$_ }';
is do { my &c = { -$_ }; ((1,3,2).max(by => &c)).gist }, '1',
    'my &c = { -$_ }';
is do { my &g = sub { 1 }; { $_ = { 5 } }(&g); (g()).gist }, '5',
    'my &g = sub { 1 }; { $_ = { 5 } }(&g)';
is do { my &g = sub { 1 }; my $c = { $_ = { 5 } }; $c(&g); (g()).gist }, '5',
    'my &g = sub { 1 }; my $c = { $_ = { 5 } }; $c(&g)';
is do { my &g = { 1 }; ({ $_ }(&g) =:= &g).gist }, 'True',
    'my &g = { 1 }';
is do { my &c = { 1 }; my (&d) = do { my &c = { 2 }; (&c,) }; (d() + c() * 10).gist }, '12',
    'my &c = { 1 }; my (&d) = do { my &c = { 2 }; (&c,) }';
