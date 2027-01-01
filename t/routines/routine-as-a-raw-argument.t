use Test;

plan 28;

# A declared routine given to a raw parameter has no container: a store into the
# parameter is refused (#25986). A `&` variable shares its container, which holds
# only code.

is do { sub gs { 1 }; sub f(\x) { x = { 6 } }; my $e = (try { f(&gs); 1 }) // $!.^name; join("", (($e, gs()),).map(*.gist)) }, '(X::Assignment::RO 1)',
    'sub gs { 1 }; sub f(x) { x = { 6 } }; my $e = (try { f(&gs); 1 }) // $!.^name';
is do { sub gs { 1 }; sub f(\x) { x = Nil }; my $e = (try { f(&gs); 1 }) // $!.^name; join("", (($e, gs()),).map(*.gist)) }, '(X::Assignment::RO 1)',
    'sub gs { 1 }; sub f(x) { x = Nil }; my $e = (try { f(&gs); 1 }) // $!.^name';
is do { sub gs { 1 }; sub f(\x) { x = 6 }; my $e = (try { f((&gs)); 1 }) // $!.^name; join("", (($e, gs()),).map(*.gist)) }, '(X::Assignment::RO 1)',
    'sub gs { 1 }; sub f(x) { x = 6 }; my $e = (try { f((&gs)); 1 }) // $!.^name';
is do { sub f(\x) { x = 6 }; my $e = (try { f(&say); 1 }) // $!.^name; join("", (($e, &say.^name),).map(*.gist)) }, '(X::Assignment::RO Sub)',
    'sub f(x) { x = 6 }; my $e = (try { f(&say); 1 }) // $!.^name';
is do { sub f(\x) { x = 6 }; my $e = (try { f(&infix:<+>); 1 }) // $!.^name; join("", (($e, 1 + 2),).map(*.gist)) }, '(X::Assignment::RO 3)',
    'sub f(x) { x = 6 }; my $e = (try { f(&infix:<+>); 1 }) // $!.^name';
is do { multi mm(Int $a) { 1 }; sub f(\x) { x = 6 }; my $e = (try { f(&mm); 1 }) // $!.^name; join("", (($e, mm(2)),).map(*.gist)) }, '(X::Assignment::RO 1)',
    'multi mm(Int $a) { 1 }; sub f(x) { x = 6 }; my $e = (try { f(&mm); 1 }) // $!.^name';
is do { sub gs { 1 }; my $f = -> \x { x = 6 }; my $e = (try { $f(&gs); 1 }) // $!.^name; join("", (($e, gs()),).map(*.gist)) }, '(X::Assignment::RO 1)',
    'sub gs { 1 }; my $f = -> x { x = 6 }; my $e = (try { $f(&gs); 1 }) // $!.^name';
is do { sub gs { 1 }; my class K { method m(\x) { x = 6 } }; my $e = (try { K.m(&gs); 1 }) // $!.^name; join("", (($e, gs()),).map(*.gist)) }, '(X::Assignment::RO 1)',
    'sub gs { 1 }; my class K { method m(x) { x = 6 } }; my $e = (try { K.m(&gs); 1 }) // $!.^name';
is do { sub gs { 1 }; sub f($x is rw) { $x = 5 }; my $e = (try { f(&gs); 1 }) // $!.^name; join("", (($e, gs()),).map(*.gist)) }, '(X::Parameter::RW 1)',
    'sub gs { 1 }; sub f($x is rw) { $x = 5 }; my $e = (try { f(&gs); 1 }) // $!.^name';
is do { sub gs { 1 }; my $s = &gs; sub f(\x) { x = 6 }; f($s); join("", (($s, gs()),).map(*.gist)) }, '(6 1)',
    'sub gs { 1 }; my $s = &gs; sub f(x) { x = 6 }; f($s)';
is do { my &c = { 1 }; sub f(\x) { x = 6 }; my $e = (try { f(&c); 1 }) // $!.^name; join("", (($e, c()),).map(*.gist)) }, '(X::TypeCheck::Assignment 1)',
    'my &c = { 1 }; sub f(x) { x = 6 }; my $e = (try { f(&c); 1 }) // $!.^name';
is do { my &c = { 1 }; sub f(\x) { x = 6 }; my $e = (try { f(&c); 1 }) // $!.message; ($e).gist }, 'Type check failed in assignment to &c; expected Callable but got Int (6)',
    'my &c = { 1 }; sub f(x) { x = 6 }; my $e = (try { f(&c); 1 }) // $!.message';
is do { my &c = { 1 }; sub f(\x) { x = { 6 } }; f(&c); (c()).gist }, '6',
    'my &c = { 1 }; sub f(x) { x = { 6 } }; f(&c)';
is do { my &c; sub f(\x) { x = { 6 } }; f(&c); (c()).gist }, '6',
    'my &c; sub f(x) { x = { 6 } }; f(&c)';
is do { my &c = { 1 }; sub f(\x) { x = Nil }; f(&c); (&c.^name).gist }, 'Callable',
    'my &c = { 1 }; sub f(x) { x = Nil }; f(&c)';
is do { my &c is default({ 3 }) = { 1 }; sub f(\x) { x = Nil }; f(&c); (c()).gist }, '3',
    'my &c is default({ 3 }) = { 1 }; sub f(x) { x = Nil }; f(&c)';
is do { my &c = { 1 }; sub f(\x) { (x.VAR.^name, x.VAR.name, x.VAR.of) }; (f(&c)).gist }, '(Scalar &c (Callable))',
    'my &c = { 1 }; sub f(x) { (x.VAR.^name, x.VAR.name, x.VAR.of) }';
is do { my &c = { 1 }; sub f($x is rw) { $x = { 9 } }; f(&c); (c()).gist }, '9',
    'my &c = { 1 }; sub f($x is rw) { $x = { 9 } }; f(&c)';
is do { my &c = { 1 }; sub f($x is rw) { $x = 9 }; my $e = (try { f(&c); 1 }) // $!.^name; join("", (($e, c()),).map(*.gist)) }, '(X::TypeCheck::Assignment 1)',
    'my &c = { 1 }; sub f($x is rw) { $x = 9 }; my $e = (try { f(&c); 1 }) // $!.^name';
is do { my &c = { 1 }; sub f($x is raw) { $x = 9 }; my $e = (try { f(&c); 1 }) // $!.^name; join("", (($e, c()),).map(*.gist)) }, '(X::TypeCheck::Assignment 1)',
    'my &c = { 1 }; sub f($x is raw) { $x = 9 }; my $e = (try { f(&c); 1 }) // $!.^name';
is do { my &c = { 1 }; sub g { f(&c) }; sub f(\x) { x = 6 }; my $e = (try { g(); 1 }) // $!.^name; join("", (($e, c()),).map(*.gist)) }, '(X::TypeCheck::Assignment 1)',
    'my &c = { 1 }; sub g { f(&c) }; sub f(x) { x = 6 }; my $e = (try { g(); 1 }) // $!.^name';
is do { my &c = { 1 }; sub g { f(&c) }; sub f(\x) { x = { 6 } }; g(); (c()).gist }, '6',
    'my &c = { 1 }; sub g { f(&c) }; sub f(x) { x = { 6 } }; g()';
is do { my &c = { 1 }; sub f(\x) { x = Nil }; f(&c); &c = { 2 }; (c()).gist }, '2',
    'my &c = { 1 }; sub f(x) { x = Nil }; f(&c); &c = { 2 }';
is do { sub h(&c is copy) { f(&c); c() }; sub f(\x) { x = { 4 } }; (h({ 1 })).gist }, '4',
    'sub h(&c is copy) { f(&c); c() }; sub f(x) { x = { 4 } }';
is do { sub h(&c) { f(&c); c() }; sub f(\x) { x = { 4 } }; my $e = (try { h({ 1 }); 1 }) // $!.^name; ($e).gist }, 'X::Assignment::RO',
    'sub h(&c) { f(&c); c() }; sub f(x) { x = { 4 } }; my $e = (try { h({ 1 }); 1 }) // $!.^name';
is do { my @a = [1, 2], [3]; my $l = @a.map({ $_ }).List; $l[0] = 5; join("", (($l.raku, @a.raku),).map(*.gist)) }, '($(5, $[3]) [5, [3]])',
    'my @a = [1, 2], [3]; my $l = @a.map({ $_ }).List; $l[0] = 5';
is do { my @a = [1, 2], [3]; my $l = @a.map({ $_ }).cache; $l[0] = 5; join("", (($l.raku, @a.raku),).map(*.gist)) }, '($(5, $[3]) [5, [3]])',
    'my @a = [1, 2], [3]; my $l = @a.map({ $_ }).cache; $l[0] = 5';
is do { my $l = (1, 2).map({ my @x = $_, 1; @x }).List; my $e = (try { $l[0] = 5; 1 }) // $!.^name; join("", (($e, $l.raku),).map(*.gist)) }, '(X::Assignment::RO $([1, 1], [2, 1]))',
    'my $l = (1, 2).map({ my @x = $_, 1; @x }).List; my $e = (try { $l[0] = 5; 1 }) // $!.^name';
