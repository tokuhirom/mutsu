use Test;

# A named sub declared inside a gather, a closure or another deferred block
# writes the variables of the enclosing scope (#23982).
plan 24;

is (do { my @o; my $x = 0; my @r = gather { sub f { $x = 5 }; f(); take 1 }; @o.push: (@r, $x).gist; @o.join("|") }).raku,
    Q｢"([1] 5)"｣;
is (do { my @o; my $x = 0; my @r = gather { sub f { $x++ }; f(); take $x; f(); take $x }; @o.push: (@r, $x).gist; @o.join("|") }).raku,
    Q｢"([1 2] 2)"｣;
is (do { my @o; my @x; my @r = gather { sub f { @x.push(1) }; f(); take 1 }; @o.push: (@r, @x).gist; @o.join("|") }).raku,
    Q｢"([1] [1])"｣;
is (do { my @o; my @x; my @r = gather { sub f { @x = 1,2 }; f(); take 1 }; @o.push: (@r, @x).gist; @o.join("|") }).raku,
    Q｢"([1] [1 2])"｣;
is (do { my @o; my $x = 0; gather { sub f { $x = 5 }; f(); take 1 }.sink; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"5"｣;
is (do { my @o; my $x = 0; my $g = gather { my sub f { $x = 5 }; f(); take 1 }; @o.push: ($x).gist; $g.eager; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"0|5"｣;
is (do { my @o; my $x = 0; my @r = gather { my &f = sub { $x = 5 }; f(); take 1 }; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"5"｣;
is (do { my @o; my $x = 0; my @r = lazy gather { sub f { $x = 5 }; f(); take 1 }; @r[0]; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"5"｣;
is (do { my @o; my $x = 0; my @r = gather for 1..2 { sub f { $x += 5 }; f(); take 1 }; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"10"｣;
is (do { my @o; my $x = 0; my @r = gather { sub f { $x = 5 }; f(); take $x; $x = 7; f(); take $x }; @o.push: (@r, $x).gist; @o.join("|") }).raku,
    Q｢"([5 5] 5)"｣;
is (do { my @o; my $x=0; sub h(&c) { my $x; c() }; h({ sub f { $x = 5 }; f(); 1 }); @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"5"｣;
is (do { my @o; my $x=0; my $l = gather { { sub f { $x = 5 }; f() }; take 1 }; $l.eager; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"5"｣;
is (do { my @o; my $i = 0; my @r = gather { sub f { while $i < 3 { take $i++ } }; while $i < 3 { f() } }; @o.push: (@r).gist; @o.join("|") }).raku,
    Q｢"[0 1 2]"｣;
is (do { my @o; my $x=0; my $l = gather { sub f { my $z = {$x = 5}; $z() }; f();  take 1 }; $l.eager; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"5"｣;
is (do { my @o; my $x=0; my $c = { sub f { $x++ }; f() }; $c() for ^3; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"3"｣;
is (do { my @o; my $x=0; await start { sub f { $x = 5 }; f() }; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"5"｣;
is (do { my @o; my $x=0; class C20 { method m { sub f { $x = 5 }; f() } }; C20.m; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"5"｣;
is (do { my @o; my $x=0; class C21 { method m { my $c = { sub f { $x = 5 }; f() }; $c() } }; C21.m; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"5"｣;
is (do { my @o; my ($x,$y)=0,0; my @r = gather { sub f { ($x,$y) = 3,4 }; f(); take 1 }; @o.push: ($x, $y).gist; @o.join("|") }).raku,
    Q｢"(3 4)"｣;
is (do { my @o; my $x=0; my @r = gather { sub g($v is rw) { $v = 6 }; sub f { g($x) }; f(); take 1 }; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"6"｣;
is (do { my @o; my %h; my @r = gather { sub f { %h<a> = 5 }; f(); take 1 }; @o.push: (%h).gist; @o.join("|") }).raku,
    Q｢"\{a => 5}"｣;
is (do { my @o; my $x = 0; my @r = gather { sub f { $x = 5 }; $x = 1; take $x; f(); take $x }; @o.push: (@r).gist; @o.join("|") }).raku,
    Q｢"[1 5]"｣;
is (do { my @o; my $x = 0; my $g := gather { sub f { $x }; take f(); take f() }; my $i := $g.iterator; @o.push: ($i.pull-one).gist; $x = 3; @o.push: ($i.pull-one).gist; @o.join("|") }).raku,
    Q｢"0|3"｣;
is (do { my @o; my $x = 0; { let $x = 2; sub f { $x }; f(); Nil }; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"0"｣;
