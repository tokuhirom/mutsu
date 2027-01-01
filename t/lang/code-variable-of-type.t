use Test;

plan 17;

# `my &c of Int` is `my Int &c`: a container for code that returns Int

is do { my &c of Int = sub (--> Int) { 1 }; my $z := &c; $z = sub (--> Int) { 2 }; (c()).gist }, '2',
    'my &c of Int = sub (--> Int) { 1 }; my $z := &c; $z = sub (--> Int) { 2 }';
is do { my Int &c = sub (--> Int) { 1 }; my $f = { c() }; my $z := &c; $z = sub (--> Int) { 2 }; ($f()).gist }, '2',
    'my Int &c = sub (--> Int) { 1 }; my $f = { c() }; my $z := &c; $z = sub (--> Int) { 2 }';
is do { my &c of Int = sub (--> Int) { 1 }; my $f = { c() }; my $z := &c; &c = sub (--> Int) { 2 }; ($f()).gist }, '2',
    'my &c of Int = sub (--> Int) { 1 }; my $f = { c() }; my $z := &c; &c = sub (--> Int) { 2 }';
is do { my &c of Int = sub (--> Int) { 1 }; sub f(\x) { x = { 6 } }; try f(&c); ($!.message).gist }, 'Type check failed in assignment to &c; expected Callable[Int] but got Block (-> ;; $_? is raw = O...)',
    'my &c of Int = sub (--> Int) { 1 }; sub f(x) { x = { 6 } }; try f(&c)';
is do { my &c of Int = sub (--> Int) { 1 }; sub g { (&c, 1) }; sub f(\x) { x = sub (--> Int) { 6 } }; f(&c); (c()).gist }, '6',
    'my &c of Int = sub (--> Int) { 1 }; sub g { (&c, 1) }; sub f(x) { x = sub (--> Int) { 6 } }; f(&c)';
is do { my &c of Int = sub (--> Int) { 1 }; sub f(\x) { x = Nil }; f(&c); (&c.raku).gist }, 'Callable[Int]',
    'my &c of Int = sub (--> Int) { 1 }; sub f(x) { x = Nil }; f(&c)';
is do { my @o; for ^2 { my &c of Int = sub (--> Int) { 1 }; my $f = { c() }; sub f(\x) { x = sub (--> Int) { 6 } }; f(&c); @o.push($f()) }; (@o).gist }, '[6 6]',
    'my @o; for ^2 { my &c of Int = sub (--> Int) { 1 }; my $f = { c() }; sub f(x) { x = sub (--> Int) { 6 } }; f(&c); @o.push($f()) }';
is do { our &pkg of Int; (&pkg.raku).gist }, 'Callable[Int]',
    'our &pkg of Int';
is do { state &c of Int; (&c.raku).gist }, 'Callable[Int]',
    'state &c of Int';
is do { use experimental :rakuast; (EVAL(Q[my &c of Int; &c.raku].AST)).gist }, 'Callable[Int]',
    'use experimental :rakuast';
is do { use experimental :rakuast; (EVAL(Q[my Int &c; &c.raku].AST)).gist }, 'Callable[Int]',
    'use experimental :rakuast';
is do { my &c of Callable; (&c.raku).gist }, 'Callable[Callable]',
    'my &c of Callable';
is do { my Callable &c; (&c.raku).gist }, 'Callable[Callable]',
    'my Callable &c';
is do { my &c of Int; (&c.of).gist }, '(Int)',
    'my &c of Int';
is do { my &c of Int = sub (--> Int) { 1 }; my $f = { c() }; ($f()).gist }, '1',
    'my &c of Int = sub (--> Int) { 1 }; my $f = { c() }';
is do { my &c of Array[Int] = sub (--> Array[Int]) { Array[Int].new(1) }; (c()).gist }, '[1]',
    'my &c of Array[Int] = sub (--> Array[Int]) { Array[Int].new(1) }';
is do { my &c of Int:D = sub (--> Int:D) { 1 }; (c()).gist }, '1',
    'my &c of Int:D = sub (--> Int:D) { 1 }';
