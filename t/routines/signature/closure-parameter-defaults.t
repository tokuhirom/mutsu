use Test;

plan 45;

# A default that makes a closure: a block, a pointy block, a WhateverCode or
# an anonymous sub, for an omitted parameter of a sub, a method and a block.

{
    sub f(:&c = { $_ + 1 }) { c(1) }
    is f(), 2, 'a block';
    is f(c => { $_ + 5 }), 6, '... replaced';
    is (f() for ^50).sum, 100, '... on every call';
    sub g(:&c = -> $x, $y = 2 { $x * $y }) { c(4) }
    is g(), 8, 'a pointy block with a default of its own';
    sub h(&c = * + 1) { c(1) }
    is h(), 2, 'a WhateverCode, positional';
    sub k(:&c = sub ($x) { return $x ~ '!' }) { c('a') }
    is k(), 'a!', 'an anonymous sub with a return';
    sub s(:$c = { 7 }) { $c() }
    is s(), 7, 'a block in a scalar parameter';
}

{
    sub f($n, :&c = { $n * 2 }) { c() }
    is f(3), 6, 'reads an earlier parameter';
    is f(4), 8, '... of its own call';
    my @made = (1..3).map: -> $n { sub m($k, :&c = { $k + $n }) { &c }; m($n * 10) };
    is @made.map({ .() }).join(','), '11,22,33', 'each call makes its own closure';
    my $total = 0;
    sub t($n, :&c = { $total += $n }) { c() }
    t($_) for ^10;
    is $total, 45, 'writes a variable outside';
    sub u($n is copy, :&c = { $n++ }) { c(); c(); $n }
    is u(5), 7, 'writes an earlier parameter';
    sub w($n is copy, :&c = { $n++ }) { &c }
    my &one = w(1); my &two = w(10);
    one(); one();
    is one(), 3, 'a kept closure keeps its variable';
    is two(), 10, '... apart from the next one';
    sub st(:&c = { state $n = 0; ++$n }) { c(); c() }
    is st(), 2, 'a state variable in the block';
    is st(), 2, '... is new in the next call';
}

{
    sub f(:&c = { &c.defined }) { c() }
    lives-ok { f() }, 'a block that names its parameter';
    sub fact(:&c = -> $n { $n < 2 ?? 1 !! $n * c($n - 1) }) { c(5) }
    is fact(), 120, '... and calls itself by it';
    sub o(:&a = { 1 }, :&b = { a() + 1 }) { b() }
    is o(), 2, 'calls an earlier parameter';
    is o(a => { 10 }), 11, '... as supplied';
    $_ = 'topic';
    sub q(:&c = { .uc }) { c('x') }
    is q(), 'X', 'the block has a topic of its own';
    is $_, 'topic', '... and leaves the outer one';
}

{
    class A {
        has $.n = 3;
        method m(:&c = { $!n * 2 }) { c() }
        method s(:&c = { self.n + 1 }) { c() }
        method p($x, &c = { $x + $.n }) { c() }
    }
    is A.new.m, 6, 'in a method: reads an attribute';
    is A.new(n => 5).s, 6, '... and self';
    is A.new.p(4), 7, '... and an earlier parameter';
    my &b = -> :&c = { 'b' } { c() };
    is b(), 'b', 'in a pointy block';
    multi mm(Int $x, :&c = { $x + 1 }) { c() }
    multi mm(Str $x, :&c = { $x ~ 1 }) { c() }
    is mm(1) ~ mm('a'), '2a1', 'in a multi';
}

{
    sub f(:&c = { sub inner($x) { $x * 3 }; inner(2) }) { c() }
    is f(), 6, 'a block that declares a sub';
    sub g(:&c = { die 'no' }) { c() }
    throws-like { g() }, X::AdHoc, message => 'no', 'a block that dies';
    sub r(:&c = { last }) { my $n = 0; for ^5 { $n++; c() }; $n }
    is r(), 1, 'a block that ends the loop it is called in';
}

# The closure, the body and other closures see one variable.
{
    sub r($n is copy, :&c = { $n }) { $n = 9; c() }
    is r(5), 9, 'the closure sees what the body assigns';
    sub w($n is copy, :$c = * + $n) { $n = 9; $c(1) }
    is w(5), 10, '... in a WhateverCode';
    sub u($n is copy, $m is copy = 2, :&c = { $n++; $m++ }) { c(); c(); "$n $m" }
    is u(5) ~ '|' ~ u(5, 7), '7 4|7 9', 'two variables, one with a default';
    sub opt(:$n is copy = 4, :&c = { $n * 2 }) { $n++; c() }
    is opt() ~ '|' ~ opt(n => 7), '10|16', 'an earlier named parameter';
    sub t(Int $n is copy, :&c = { $n = 'x' }) { c(); $n }
    dies-ok { t(5) }, 'the closure keeps to the type of the parameter';
    sub nat(int $n is copy, :&c = { $n = $n + 1 }) { c(); c(); $n }
    is nat(4), 6, 'a native parameter';
    sub ff($n is copy, :&c = { $n++ }) { $n < 3 ?? ff($n + 1) !! do { c(); $n } }
    is ff(0), 4, 'in a recursive sub';
    sub dq($n is copy, :&c = { { $n++ }() }) { c(); $n }
    is dq(5), 6, 'a closure in the closure';
    sub rw($n is rw, :&c = { $n++ }) { c() }
    my $v = 1;
    rw($v);
    is $v, 2, 'an `is rw` parameter reaches the caller';
    class B { method n($n is copy, :&c = { $n++ }) { c(); c(); $n } }
    is B.n(5), 7, 'in a method';
    my $p = -> $n is copy, &c = { $n++ } { c(); c(); $n };
    is $p(5), 7, 'in a pointy block';
    multi mm(Int $n is copy where * > 1, :&c = { $n++ }) { c(); c(); $n }
    is mm(5), 7, 'in a multi with a where clause';
}

{
    sub helper { 'outer' }
    sub f(&helper, :&b = { helper() }) { b() }
    is f({ 'given' }), 'given', 'a call names the parameter, not the sub around it';
    sub two(&f, &g = { f() ~ 'g' }, &h = { g() ~ 'h' }) { h() }
    is two({ 'f' }), 'fgh', 'a default calls the one before it';
    class C { method m(&a, :&b = { a() + 1 }) { b() } }
    is C.m({ 10 }), 11, 'in a method';
}
