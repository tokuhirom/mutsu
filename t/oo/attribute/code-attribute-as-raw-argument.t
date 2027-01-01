use Test;

# A raw or rw parameter given &!cb stores into the attribute (#26004).

plan 19;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    my class A { has &.cb; sub f(\x) { x = { 2 } }; method m { &!cb = { 1 }; f(&!cb); &!cb() } }; out A.new.m;
    is @out.join('~'), '2', 'my class A { has &.cb; sub f(\\x) { x = { 2 } }; method m { &!cb = { 1 }; f(&!cb); &!cb() } }; say A.';
}

{
    @out = ();
    my class A { has &!cb = { 1 }; sub f($x is rw) { $x = { 2 } }; method m { f(&!cb); &!cb() } }; out A.new.m;
    is @out.join('~'), '2', 'my class A { has &!cb = { 1 }; sub f($x is rw) { $x = { 2 } }; method m { f(&!cb); &!cb() } }; say A';
}

{
    @out = ();
    my class A { has &!cb = { 1 }; sub f($x is raw) { $x = { 2 } }; method m { f(&!cb); &!cb() } }; out A.new.m;
    is @out.join('~'), '2', 'my class A { has &!cb = { 1 }; sub f($x is raw) { $x = { 2 } }; method m { f(&!cb); &!cb() } }; say ';
}

{
    @out = ();
    my class A { has &!cb = { 1 }; method f(\x) { x = { 2 } }; method m { self.f(&!cb); &!cb() } }; out A.new.m;
    is @out.join('~'), '2', 'my class A { has &!cb = { 1 }; method f(\\x) { x = { 2 } }; method m { self.f(&!cb); &!cb() } }; say ';
}

{
    @out = ();
    my class A { has &!cb = { 1 }; method m { my $r := &!cb; $r = { 2 }; &!cb() } }; out A.new.m;
    is @out.join('~'), '2', 'my class A { has &!cb = { 1 }; method m { my $r := &!cb; $r = { 2 }; &!cb() } }; say A.new.m';
}

{
    @out = ();
    my class A { has &!cb = { 1 }; sub f(\x) { x = 5 }; method m { try { f(&!cb) }; out $!.^name; &!cb() } }; out A.new.m;
    is @out.join('~'), 'X::TypeCheck::Assignment~1', 'my class A { has &!cb = { 1 }; sub f(\\x) { x = 5 }; method m { try { f(&!cb) }; say $!.^name; &!cb()';
}

{
    @out = ();
    my class A { has &!cb = { 1 }; method m { my \r = &!cb; r = { 2 }; &!cb() } }; out A.new.m;
    is @out.join('~'), '2', 'my class A { has &!cb = { 1 }; method m { my \\r = &!cb; r = { 2 }; &!cb() } }; say A.new.m';
}

{
    @out = ();
    my class A { has &!cb = { 1 }; method m { given &!cb { $_ = { 2 } }; &!cb() } }; out A.new.m;
    is @out.join('~'), '2', 'my class A { has &!cb = { 1 }; method m { given &!cb { $_ = { 2 } }; &!cb() } }; say A.new.m';
}

{
    @out = ();
    my class A { has &.cb is rw = { 1 }; }; my $o = A.new; sub f(\x) { x = { 2 } }; f($o.cb); out $o.cb.();
    is @out.join('~'), '2', 'my class A { has &.cb is rw = { 1 }; }; my $o = A.new; sub f(\\x) { x = { 2 } }; f($o.cb); say $o.cb.';
}

{
    @out = ();
    my class A { has Int &.cb is rw = sub (--> Int) { 1 }; }; my $o = A.new; try { $o.cb = { 3 } }; out $!.^name;
    is @out.join('~'), 'X::TypeCheck::Assignment', 'my class A { has Int &.cb is rw = sub (--> Int) { 1 }; }; my $o = A.new; try { $o.cb = { 3 } }; say ';
}

{
    @out = ();
    my class A { has Int &.cb is rw = sub (--> Int) { 1 }; sub f(\x) { x = sub (--> Int) { 2 } }; method m { f(&!cb); &!cb() } }; out A.new.m;
    is @out.join('~'), '2', 'my class A { has Int &.cb is rw = sub (--> Int) { 1 }; sub f(\\x) { x = sub (--> Int) { 2 } }; method';
}

{
    @out = ();
    my class A { has Int &.cb is rw = sub (--> Int) { 1 }; sub f(\x) { x = { 2 } }; method m { try { f(&!cb) }; out $!.^name; &!cb() } }; out A.new.m;
    is @out.join('~'), 'X::TypeCheck::Assignment~1', 'my class A { has Int &.cb is rw = sub (--> Int) { 1 }; sub f(\\x) { x = { 2 } }; method m { try { f(&';
}

{
    @out = ();
    my class A { has &!cb = { 1 }; sub f(\x) { x = Nil }; method m { f(&!cb); &!cb.raku } }; out A.new.m;
    is @out.join('~'), 'Callable', 'my class A { has &!cb = { 1 }; sub f(\\x) { x = Nil }; method m { f(&!cb); &!cb.raku } }; say A.new.m';
}

{
    @out = ();
    my class A { has &!cb is default({ 7 }) = { 1 }; sub f(\x) { x = Nil }; method m { f(&!cb); &!cb() } }; out A.new.m;
    is @out.join('~'), '7', 'my class A { has &!cb is default({ 7 }) = { 1 }; sub f(\\x) { x = Nil }; method m { f(&!cb); &!cb() }';
}

{
    @out = ();
    my class A { has &!cb; sub f(\x) { x = { 2 } }; method m { f(&!cb); &!cb() } }; out A.new.m;
    is @out.join('~'), '2', 'my class A { has &!cb; sub f(\\x) { x = { 2 } }; method m { f(&!cb); &!cb() } }; say A.new.m';
}

{
    @out = ();
    my class A { has &!cb = { 1 }; has $!cb2 = 1; sub f(\x, \y) { x = { 2 }; y = 3 }; method m { f(&!cb, $!cb2); &!cb(), $!cb2 } }; out A.new.m;
    is @out.join('~'), '(2 3)', 'my class A { has &!cb = { 1 }; has $!cb2 = 1; sub f(\\x, \\y) { x = { 2 }; y = 3 }; method m { f(&!cb,';
}

{
    @out = ();
    my class A { has &.cb = { 1 }; sub f(&x) { x() }; method m { f(&!cb), &!cb.(), &.cb.() } }; out A.new.m;
    is @out.join('~'), '(1 1 1)', 'my class A { has &.cb = { 1 }; sub f(&x) { x() }; method m { f(&!cb), &!cb.(), &.cb.() } }; say A.ne';
}

{
    @out = ();
    my class A { has &.cb = { 1 }; sub f(\x) { x = { 2 } }; method m { f(&!cb); my $s = { &!cb() }; $s() } }; my $a = A.new; out $a.m, $a.cb.(), $a.clone.cb.();
    is @out.join('~'), '222', 'my class A { has &.cb = { 1 }; sub f(\\x) { x = { 2 } }; method m { f(&!cb); my $s = { &!cb() }; $s()';
}

{
    @out = ();
    role R { has &!cb = { 1 }; sub f(\x) { x = { 2 } }; method m { f(&!cb); &!cb() } }; my class A does R {}; out A.new.m;
    is @out.join('~'), '2', 'role R { has &!cb = { 1 }; sub f(\\x) { x = { 2 } }; method m { f(&!cb); &!cb() } }; my class A does ';
}
