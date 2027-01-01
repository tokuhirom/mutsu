use Test;

# A routine or block that answers |@a hands over the elements of the array.

plan 50;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    my @a=1,2; my &f = { |@a }; $_ = 5 for f(); out @a;
    is @out.join('~'), '[5 5]', 'my @a=1,2; my &f = { |@a }; $_ = 5 for f(); say @a';
}

{
    @out = ();
    my @a=1,2; my &f = { |@a }; f()[0] = 5; out @a;
    is @out.join('~'), '[5 2]', 'my @a=1,2; my &f = { |@a }; f()[0] = 5; say @a';
}

{
    @out = ();
    my @a=1,2; my &f = -> { |@a }; $_ = 5 for f(); out @a;
    is @out.join('~'), '[5 5]', 'my @a=1,2; my &f = -> { |@a }; $_ = 5 for f(); say @a';
}

{
    @out = ();
    my @a=1,2; my &f = -> @x { |@x }; $_ = 5 for f(@a); out @a;
    is @out.join('~'), '[5 5]', 'my @a=1,2; my &f = -> @x { |@x }; $_ = 5 for f(@a); say @a';
}

{
    @out = ();
    my @a=1,2; sub f(@x) { |@x }; $_=5 for f(@a); out @a;
    is @out.join('~'), '[5 5]', 'my @a=1,2; sub f(@x) { |@x }; $_=5 for f(@a); say @a';
}

{
    @out = ();
    my @a=1,2; sub f(@x) { slip @x }; $_=5 for f(@a); out @a;
    is @out.join('~'), '[5 5]', 'my @a=1,2; sub f(@x) { slip @x }; $_=5 for f(@a); say @a';
}

{
    @out = ();
    my @a=1,2; sub f(@x) { return |@x }; $_=5 for f(@a); out @a;
    is @out.join('~'), '[5 5]', 'my @a=1,2; sub f(@x) { return |@x }; $_=5 for f(@a); say @a';
}

{
    @out = ();
    my @a=1,2; sub f(\x) { |x }; $_=5 for f(@a); out @a;
    is @out.join('~'), '[5 5]', 'my @a=1,2; sub f(\\x) { |x }; $_=5 for f(@a); say @a';
}

{
    @out = ();
    my @a=1,2; sub f($x) { |$x }; $_=5 for f(@a); out @a;
    is @out.join('~'), '[5 5]', 'my @a=1,2; sub f($x) { |$x }; $_=5 for f(@a); say @a';
}

{
    @out = ();
    my @a=1,2; sub f($x) { |@$x }; $_=5 for f(@a); out @a;
    is @out.join('~'), '[5 5]', 'my @a=1,2; sub f($x) { |@$x }; $_=5 for f(@a); say @a';
}

{
    @out = ();
    my @a=1,2; sub f(@x is copy) { |@x }; $_=5 for f(@a); out @a;
    is @out.join('~'), '[1 2]', 'my @a=1,2; sub f(@x is copy) { |@x }; $_=5 for f(@a); say @a';
}

{
    @out = ();
    my @a=1,2; sub f(*@x) { |@x }; $_=5 for f(@a); out @a;
    is @out.join('~'), '[1 2]', 'my @a=1,2; sub f(*@x) { |@x }; $_=5 for f(@a); say @a';
}

{
    @out = ();
    my @a=1,2; sub f(@x) { @x }; $_=5 for f(@a); out @a;
    is @out.join('~'), '[5 5]', 'my @a=1,2; sub f(@x) { @x }; $_=5 for f(@a); say @a';
}

{
    @out = ();
    my @a=1,2; my class A { method f(@x) { |@x } }; $_=5 for A.f(@a); out @a;
    is @out.join('~'), '[5 5]', 'my @a=1,2; my class A { method f(@x) { |@x } }; $_=5 for A.f(@a); say @a';
}

{
    @out = ();
    my @a=1,2; my class A { has @.x; method f() { |@!x } }; my $o = A.new(x=>@a); $_=5 for $o.f; out @a, $o.x;
    is @out.join('~'), '[1 2][5 5]', 'my @a=1,2; my class A { has @.x; method f() { |@!x } }; my $o = A.new(x=>@a); $_=5 for $o.f; say @a,';
}

{
    @out = ();
    my @a=1,2; my class A { has @.x; method f() { |@.x } }; my $o = A.new(x=>@a); $_=5 for $o.f; out @a, $o.x;
    is @out.join('~'), '[1 2][5 5]', 'my @a=1,2; my class A { has @.x; method f() { |@.x } }; my $o = A.new(x=>@a); $_=5 for $o.f; say @a,';
}

{
    @out = ();
    my @a=1,2; my @r = (1,).map({ |@a }); @r[0] = 9; out @a;
    is @out.join('~'), '[1 2]', 'my @a=1,2; my @r = (1,).map({ |@a }); @r[0] = 9; say @a';
}

{
    @out = ();
    my @a=1,2; my &f = { |@a }; my @r = f(); @r[0] = 9; out @a;
    is @out.join('~'), '[1 2]', 'my @a=1,2; my &f = { |@a }; my @r = f(); @r[0] = 9; say @a';
}

{
    @out = ();
    my @a=1,2; my &f = { |@a }; my $r = f(); @a[0] = 9; out $r;
    is @out.join('~'), '(9 2)', 'my @a=1,2; my &f = { |@a }; my $r = f(); @a[0] = 9; say $r';
}

{
    @out = ();
    my @a=1,2; my &f = { |@a }; my $r = [f()]; @a[0] = 9; out $r;
    is @out.join('~'), '[1 2]', 'my @a=1,2; my &f = { |@a }; my $r = [f()]; @a[0] = 9; say $r';
}

{
    @out = ();
    my @a=1,2; my &f = { |@a }; my $r = (f(), 3); @a[0] = 9; out $r;
    is @out.join('~'), '(9 2 3)', 'my @a=1,2; my &f = { |@a }; my $r = (f(), 3); @a[0] = 9; say $r';
}

{
    @out = ();
    my @a=1,2; my &f = { |@a }; out f().raku, f().WHAT;
    is @out.join('~'), 'slip(1, 2)(Slip)', 'my @a=1,2; my &f = { |@a }; say f().raku, f().WHAT';
}

{
    @out = ();
    my @a=1,2; sub f(@x) { |@x }; out f(@a).raku, [f(@a)], (f(@a), 1).elems;
    is @out.join('~'), 'slip(1, 2)[1 2]3', 'my @a=1,2; sub f(@x) { |@x }; say f(@a).raku, [f(@a)], (f(@a), 1).elems';
}

{
    @out = ();
    my @a=1,2; sub f(@x) { |@x }; my $r = f(@a); @a[0] = 9; out $r;
    is @out.join('~'), '(9 2)', 'my @a=1,2; sub f(@x) { |@x }; my $r = f(@a); @a[0] = 9; say $r';
}

{
    @out = ();
    my @a=1,2; my &f = { slip @a }; $_=5 for f(); out @a;
    is @out.join('~'), '[5 5]', 'my @a=1,2; my &f = { slip @a }; $_=5 for f(); say @a';
}

{
    @out = ();
    my @a=1,2; my &f = { |@a, 3 }; try { $_=5 for f() }; out @a;
    is @out.join('~'), '[5 5]', 'my @a=1,2; my &f = { |@a, 3 }; try { $_=5 for f() }; say @a';
}

{
    @out = ();
    my @a=1,2; sub f { |@a, 3 }; try { $_=5 for f() }; out @a;
    is @out.join('~'), '[5 5]', 'my @a=1,2; sub f { |@a, 3 }; try { $_=5 for f() }; say @a';
}

{
    @out = ();
    my @a=1,2; my &f = { @a[0,1] }; $_=5 for f(); out @a;
    is @out.join('~'), '[5 5]', 'my @a=1,2; my &f = { @a[0,1] }; $_=5 for f(); say @a';
}

{
    @out = ();
    my @a=1,2; my &f = { @a.Slip }; $_=5 for f(); out @a;
    is @out.join('~'), '[5 5]', 'my @a=1,2; my &f = { @a.Slip }; $_=5 for f(); say @a';
}

{
    @out = ();
    my @a=1,2; sub f { @a.Slip }; $_=5 for f(); out @a;
    is @out.join('~'), '[5 5]', 'my @a=1,2; sub f { @a.Slip }; $_=5 for f(); say @a';
}

{
    @out = ();
    my @a=1,2; sub f { @a.list }; $_=5 for f(); out @a;
    is @out.join('~'), '[5 5]', 'my @a=1,2; sub f { @a.list }; $_=5 for f(); say @a';
}

{
    @out = ();
    my @a=1,2; my $r = do { |@a }; try $r[0] = 5; out @a;
    is @out.join('~'), '[5 2]', 'my @a=1,2; my $r = do { |@a }; try $r[0] = 5; say @a';
}

{
    @out = ();
    my @a=1,2; $_=5 for do { |@a }; out @a;
    is @out.join('~'), '[5 5]', 'my @a=1,2; $_=5 for do { |@a }; say @a';
}

{
    @out = ();
    my @a=1,2; if 1 { $_=5 for do if 1 { |@a } }; out @a;
    is @out.join('~'), '[5 5]', 'my @a=1,2; if 1 { $_=5 for do if 1 { |@a } }; say @a';
}

{
    @out = ();
    my int @a=1,2; my &f = { |@a }; try { $_ = 5 for f() }; out @a;
    is @out.join('~'), '[5 5]', 'my int @a=1,2; my &f = { |@a }; try { $_ = 5 for f() }; say @a';
}

{
    @out = ();
    my @a=1,2; sub f(@x) { |@x }; sub g(@x) { |f(@x) }; $_ = 5 for g(@a); out @a;
    is @out.join('~'), '[5 5]', 'my @a=1,2; sub f(@x) { |@x }; sub g(@x) { |f(@x) }; $_ = 5 for g(@a); say @a';
}

{
    @out = ();
    my @a=1,2; my @r = do for 1..2 { |@a }; @r[0] = 8; out @a, @r;
    is @out.join('~'), '[1 2][8 2 1 2]', 'my @a=1,2; my @r = do for 1..2 { |@a }; @r[0] = 8; say @a, @r';
}

{
    @out = ();
    my @a=1,2; $_=5 for (1 ?? (|@a) !! 3); out @a;
    is @out.join('~'), '[5 5]', 'my @a=1,2; $_=5 for (1 ?? (|@a) !! 3); say @a';
}

{
    @out = ();
    my @a=1,2; my @r = (1..3).map({ |@a }); @a[0] = 8; out @r;
    is @out.join('~'), '[1 2 1 2 1 2]', 'my @a=1,2; my @r = (1..3).map({ |@a }); @a[0] = 8; say @r';
}

{
    @out = ();
    my @a=1,2; my @r = (1..3).flatmap({ |@a }); @a[0] = 8; out @r;
    is @out.join('~'), '[1 2 1 2 1 2]', 'my @a=1,2; my @r = (1..3).flatmap({ |@a }); @a[0] = 8; say @r';
}

{
    @out = ();
    my @a=1,2; sub f($x) { if $x { |@a } else { 3 } }; $_=7 for f(1); out @a;
    is @out.join('~'), '[7 7]', 'my @a=1,2; sub f($x) { if $x { |@a } else { 3 } }; $_=7 for f(1); say @a';
}

{
    @out = ();
    my @a=1,2; sub f($x) { if $x { my @b = 4,5; |@b } else { 3 } }; out f(1), f(0);
    is @out.join('~'), '(4 5)3', 'my @a=1,2; sub f($x) { if $x { my @b = 4,5; |@b } else { 3 } }; say f(1), f(0)';
}

{
    @out = ();
    sub f($x) { |$x }; out f(3), f("a"), f((1,2)), f([1,2]), f({a=>1}).raku;
    is @out.join('~'), '(3)(a)(1 2)(1 2)slip(:a(1),)', 'sub f($x) { |$x }; say f(3), f("a"), f((1,2)), f([1,2]), f({a=>1}).raku';
}

{
    @out = ();
    sub f(\x) { |x }; out f(3), f("a"), f((1,2)), f([1,2]), f({a=>1}).raku, f(1..3);
    is @out.join('~'), '(3)(a)(1 2)(1 2)slip(:a(1),)(1 2 3)', 'sub f(\\x) { |x }; say f(3), f("a"), f((1,2)), f([1,2]), f({a=>1}).raku, f(1..3)';
}

{
    @out = ();
    sub f($x) { |$x }; my $y = [1,2]; my $r = f($y); $y[0] = 9; out $r;
    is @out.join('~'), '(9 2)', 'sub f($x) { |$x }; my $y = [1,2]; my $r = f($y); $y[0] = 9; say $r';
}

{
    @out = ();
    sub f($x) { |$x }; sub g(|c) { c.raku }; out g(f([1,2])), g(|f([1,2]));
    is @out.join('~'), '\\(slip(1, 2))\\(1, 2)', 'sub f($x) { |$x }; sub g(|c) { c.raku }; say g(f([1,2])), g(|f([1,2]))';
}

{
    @out = ();
    my %h=a=>1; sub f(%x) { |%x }; out f(%h).raku; $_.value = 3 for f(%h); out %h;
    is @out.join('~'), 'slip(:a(1),)~{a => 3}', 'my %h=a=>1; sub f(%x) { |%x }; say f(%h).raku; $_.value = 3 for f(%h); say %h';
}

{
    @out = ();
    sub f(@x) { |@x }; out f([1,Nil,3]).raku; my @q; @q[2] = 1; out f(@q).raku, @q.raku;
    is @out.join('~'), 'slip(1, Any, 3)~slip(Any, Any, 1)[Any, Any, 1]', 'sub f(@x) { |@x }; say f([1,Nil,3]).raku; my @q; @q[2] = 1; say f(@q).raku, @q.raku';
}

{
    @out = ();
    sub f(@x) { |@x }; my @a = 1,2; f(@a); my $c = @a; out @a.raku, $c.raku; @a.push(3); out @a;
    is @out.join('~'), '[1, 2]$[1, 2]~[1 2 3]', 'sub f(@x) { |@x }; my @a = 1,2; f(@a); my $c = @a; say @a.raku, $c.raku; @a.push(3); say @a';
}

{
    @out = ();
    sub f(@x) { |@x }; my @a = 1,2; my $s = f(@a).sum; out $s, f(@a).join("-"), f(@a).sort, f(@a) + 1, f(@a) ~ "x";
    is @out.join('~'), '31-2(1 2)31 2x', 'sub f(@x) { |@x }; my @a = 1,2; my $s = f(@a).sum; say $s, f(@a).join("-"), f(@a).sort, f(@a) + 1, f';
}
