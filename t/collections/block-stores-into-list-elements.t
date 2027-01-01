use Test;

# List methods that call a block on each element hand it the element's own
# container, so what the block stores changes the Array (#26005).

plan 51;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    my @a=3,1,2; out @a.minmax({ -$_ }), @a;
    is @out.join('~'), '3..1[3 1 2]', 'my @a=3,1,2; say @a.minmax({ -$_ }), @a';
}

{
    @out = ();
    my @a=3,1,2; out @a.minmax(:by({ $_++ })), @a;
    is @out.join('~'), '2..3[3 2 3]', 'my @a=3,1,2; say @a.minmax(:by({ $_++ })), @a';
}

{
    @out = ();
    my @a=3,[1,2]; out @a.minmax({ $_ + 0 }), @a;
    is @out.join('~'), '1..3[3 [1 2]]', 'my @a=3,[1,2]; say @a.minmax({ $_ + 0 }), @a';
}

{
    @out = ();
    my $x=3; my $y=1; out ($x,$y).minmax({ -$_ }), $x;
    is @out.join('~'), '3..13', 'my $x=3; my $y=1; say ($x,$y).minmax({ -$_ }), $x';
}

{
    @out = ();
    my @a=3,Int,2; out @a.minmax({ $_++ }), @a;
    is @out.join('~'), '3..3[3 (Int) 3]', 'my @a=3,Int,2; say @a.minmax({ $_++ }), @a';
}

{
    @out = ();
    out minmax(3,1,2, :by({ -$_ }));
    is @out.join('~'), '3..1', 'say minmax(3,1,2, :by({ -$_ }))';
}

{
    @out = ();
    my @a=3,1,2; out minmax(@a, :by({ -$_ }));
    is @out.join('~'), '3..1', 'my @a=3,1,2; say minmax(@a, :by({ -$_ }))';
}

{
    @out = ();
    my @a=3,1,2; out @a.minmax(-> $x { $x * 2 }), @a;
    is @out.join('~'), '1..3[3 1 2]', 'my @a=3,1,2; say @a.minmax(-> $x { $x * 2 }), @a';
}

{
    @out = ();
    my @a=3,1,2; sub st(\x) { my $y := x; $y = $y+10; x }; my @r=@a.sort({ st($_) }); out @a, @r;
    is @out.join('~'), '[3 1 2][11 12 13]', 'my @a=3,1,2; sub st(\\x) { my $y := x; $y = $y+10; x }; my @r=@a.sort({ st($_) }); say @a, @r';
}

{
    @out = ();
    my @a=3,1,2; sub st(\x) { x = x+10; x }; my @r=@a.sort({ st($_) }); out @a, @r;
    is @out.join('~'), '[3 1 2][11 12 13]', 'my @a=3,1,2; sub st(\\x) { x = x+10; x }; my @r=@a.sort({ st($_) }); say @a, @r';
}

{
    @out = ();
    my @a=3,1,2; my @r=@a.sort({ $_++ }); out @a, @r;
    is @out.join('~'), '[3 1 2][2 3 4]', 'my @a=3,1,2; my @r=@a.sort({ $_++ }); say @a, @r';
}

{
    @out = ();
    my @a=3,1,2; sub st(\x) { x = x+10; x }; my %r=@a.classify({ st($_) }); out @a, %r;
    is @out.join('~'), '[13 11 12]{11 => [11], 12 => [12], 13 => [13]}', 'my @a=3,1,2; sub st(\\x) { x = x+10; x }; my %r=@a.classify({ st($_) }); say @a, %r';
}

{
    @out = ();
    my @a=3,1,2; my %r=@a.classify({ $_++ }); out @a, %r;
    is @out.join('~'), '[4 2 3]{1 => [2], 2 => [3], 3 => [4]}', 'my @a=3,1,2; my %r=@a.classify({ $_++ }); say @a, %r';
}

{
    @out = ();
    my @a=3,1,2; sub st(\x) { x = x+10; x }; my %r=@a.categorize({ st($_) }); out @a, %r;
    is @out.join('~'), '[13 11 12]{11 => [11], 12 => [12], 13 => [13]}', 'my @a=3,1,2; sub st(\\x) { x = x+10; x }; my %r=@a.categorize({ st($_) }); say @a, %r';
}

{
    @out = ();
    my @a=3,1,2; sub st(\x) { x = x+10; x }; out @a.min({ st($_) }), @a;
    is @out.join('~'), '11[3 11 12]', 'my @a=3,1,2; sub st(\\x) { x = x+10; x }; say @a.min({ st($_) }), @a';
}

{
    @out = ();
    my @a=3,1,2; sub st(\x) { x = x+10; x }; out @a.max({ st($_) }), @a;
    is @out.join('~'), '13[3 11 12]', 'my @a=3,1,2; sub st(\\x) { x = x+10; x }; say @a.max({ st($_) }), @a';
}

{
    @out = ();
    my @a=3,1,2; out @a.min({ $_++ }), @a;
    is @out.join('~'), '2[3 2 3]', 'my @a=3,1,2; say @a.min({ $_++ }), @a';
}

{
    @out = ();
    my @a=3,1,2; out @a.max({ $_++ }), @a;
    is @out.join('~'), '4[3 2 3]', 'my @a=3,1,2; say @a.max({ $_++ }), @a';
}

{
    @out = ();
    my @a=3,1,2; out @a.minmax({ $_++ }), @a;
    is @out.join('~'), '2..3[3 2 3]', 'my @a=3,1,2; say @a.minmax({ $_++ }), @a';
}

{
    @out = ();
    my @a=3,1,2; sub st(\x) { x = x+10; x }; out @a.minmax({ st($_) }), @a;
    is @out.join('~'), '11..3[3 11 12]', 'my @a=3,1,2; sub st(\\x) { x = x+10; x }; say @a.minmax({ st($_) }), @a';
}

{
    @out = ();
    my @a=3,1,2; sub st(\x) { x = x+10; x }; out @a.unique(as => { st($_) }), @a;
    is @out.join('~'), '(13 11 12)[13 11 12]', 'my @a=3,1,2; sub st(\\x) { x = x+10; x }; say @a.unique(as => { st($_) }), @a';
}

{
    @out = ();
    my @a=3,1,2; out @a.unique(as => { $_++ }), @a;
    is @out.join('~'), '(4 2 3)[4 2 3]', 'my @a=3,1,2; say @a.unique(as => { $_++ }), @a';
}

{
    @out = ();
    my @a=3,1,2; out @a.squish(as => { $_++ }), @a;
    is @out.join('~'), '(4 2 3)[4 2 3]', 'my @a=3,1,2; say @a.squish(as => { $_++ }), @a';
}

{
    @out = ();
    my @a=3,1,2; out @a.repeated(as => { $_++ }), @a;
    is @out.join('~'), '()[4 2 3]', 'my @a=3,1,2; say @a.repeated(as => { $_++ }), @a';
}

{
    @out = ();
    my @a=3,1,2; out @a.first({ $_++; $_ > 2 }), @a;
    is @out.join('~'), '4[4 1 2]', 'my @a=3,1,2; say @a.first({ $_++; $_ > 2 }), @a';
}

{
    @out = ();
    my @a=3,1,2; sub st(\x) { x = x+10; x }; out @a.first({ st($_) > 11 }), @a;
    is @out.join('~'), '13[13 1 2]', 'my @a=3,1,2; sub st(\\x) { x = x+10; x }; say @a.first({ st($_) > 11 }), @a';
}

{
    @out = ();
    my @a=3,1,2; out @a.toggle({ $_++; True }), @a;
    is @out.join('~'), '(4 2 3)[4 2 3]', 'my @a=3,1,2; say @a.toggle({ $_++; True }), @a';
}

{
    @out = ();
    my $r=[3,1,2]; my @r=$r.sort({ $_++ }); out $r, @r;
    is @out.join('~'), '[3 1 2][2 3 4]', 'my $r=[3,1,2]; my @r=$r.sort({ $_++ }); say $r, @r';
}

{
    @out = ();
    my class C { has @.l = 3,1,2; method m { @!l.sort({ $_++ }) } }; my $o = C.new; out $o.m, $o.l;
    is @out.join('~'), '(2 3 4)[3 1 2]', 'my class C { has @.l = 3,1,2; method m { @!l.sort({ $_++ }) } }; my $o = C.new; say $o.m, $o.l';
}

{
    @out = ();
    my class C { has @.l = 3,1,2 }; my $o = C.new; out $o.l.sort({ $_++ }), $o.l;
    is @out.join('~'), '(2 3 4)[3 1 2]', 'my class C { has @.l = 3,1,2 }; my $o = C.new; say $o.l.sort({ $_++ }), $o.l';
}

{
    @out = ();
    my @a=3,1,2; my @r=@a.sort(-> $x is rw { $x++ }); out @a, @r;
    is @out.join('~'), '[3 1 2][2 3 4]', 'my @a=3,1,2; my @r=@a.sort(-> $x is rw { $x++ }); say @a, @r';
}

{
    @out = ();
    my @a=3,1,2; my @r=@a.sort(-> \x { x++ }); out @a, @r;
    is @out.join('~'), '[3 1 2][2 3 4]', 'my @a=3,1,2; my @r=@a.sort(-> \\x { x++ }); say @a, @r';
}

{
    @out = ();
    my @a=3,1,2; my @r=@a.sort(-> \x, \y { x <=> y }); out @a, @r;
    is @out.join('~'), '[3 1 2][1 2 3]', 'my @a=3,1,2; my @r=@a.sort(-> \\x, \\y { x <=> y }); say @a, @r';
}

{
    @out = ();
    my @a=3,1,2; my @r=@a.sort({ $^a <=> $^b }); out @a, @r;
    is @out.join('~'), '[3 1 2][1 2 3]', 'my @a=3,1,2; my @r=@a.sort({ $^a <=> $^b }); say @a, @r';
}

{
    @out = ();
    my @a=3,1,2; my @r=@a.sort(-> \x { -x }); out @a, @r; @r[0] = 9; out @a;
    is @out.join('~'), '[3 1 2][3 2 1]~[3 1 2]', 'my @a=3,1,2; my @r=@a.sort(-> \\x { -x }); say @a, @r; @r[0] = 9; say @a';
}

{
    @out = ();
    my @a=3,1,2; my $r=@a.unique(as => -> \x { x % 2 }); out @a, $r;
    is @out.join('~'), '[3 1 2](3 2)', 'my @a=3,1,2; my $r=@a.unique(as => -> \\x { x % 2 }); say @a, $r';
}

{
    @out = ();
    my @a=3,1,2; my @r=@a.sort({ foo($_) }); sub foo($x) { -$x }; out @a, @r;
    is @out.join('~'), '[3 1 2][3 2 1]', 'my @a=3,1,2; my @r=@a.sort({ foo($_) }); sub foo($x) { -$x }; say @a, @r';
}

{
    @out = ();
    my @a=3,1,2; my @r=@a.sort({ foo($_) }); multi foo(Int \x) { x++ }; out @a, @r;
    is @out.join('~'), '[3 1 2][2 3 4]', 'my @a=3,1,2; my @r=@a.sort({ foo($_) }); multi foo(Int \\x) { x++ }; say @a, @r';
}

{
    @out = ();
    my Int @a=3,1,2; my @r=@a.sort({ $_++ }); out @a, @r.^name;
    is @out.join('~'), '[3 1 2]Array', 'my Int @a=3,1,2; my @r=@a.sort({ $_++ }); say @a, @r.^name';
}

{
    @out = ();
    my Int @a=3,1,2; try { @a.sort({ $_ = "a" }) }; out $!.^name, @a;
    is @out.join('~'), 'X::TypeCheck::Assignment[3 1 2]', 'my Int @a=3,1,2; try { @a.sort({ $_ = "a" }) }; say $!.^name, @a';
}

{
    @out = ();
    my @a=3,1,2; my %r=@a.classify({ $_++ }, as => { $_ * 2 }); out @a, %r;
    is @out.join('~'), '[4 2 3]{1 => [4], 2 => [6], 3 => [8]}', 'my @a=3,1,2; my %r=@a.classify({ $_++ }, as => { $_ * 2 }); say @a, %r';
}

{
    @out = ();
    my @a=3,1,2; out @a.sort({ s/3/5/; $_ }), @a;
    is @out.join('~'), '(1 2 5)[3 1 2]', 'my @a=3,1,2; say @a.sort({ s/3/5/; $_ }), @a';
}

{
    @out = ();
    my @a="b a","c"; out @a.sort({ s/a/5/; $_ }), @a;
    is @out.join('~'), '(b 5 c)[b a c]', 'my @a="b a","c"; say @a.sort({ s/a/5/; $_ }), @a';
}

{
    @out = ();
    my @a=3,1,2; out @a.sort({ my $x = $_; $x++ }), @a;
    is @out.join('~'), '(1 2 3)[3 1 2]', 'my @a=3,1,2; say @a.sort({ my $x = $_; $x++ }), @a';
}

{
    @out = ();
    my @a=(3,1),(1,2); out @a.sort({ .[0] }), @a;
    is @out.join('~'), '((1 2) (3 1))[(3 1) (1 2)]', 'my @a=(3,1),(1,2); say @a.sort({ .[0] }), @a';
}

{
    @out = ();
    my @a=[3,1],[1,2]; out @a.sort({ .[0]++ }), @a;
    is @out.join('~'), '([2 2] [4 1])[[4 1] [2 2]]', 'my @a=[3,1],[1,2]; say @a.sort({ .[0]++ }), @a';
}

{
    @out = ();
    my @a=[3,1],[1,2]; out @a.sort({ .push(1); .[0] }), @a;
    is @out.join('~'), '([1 2 1] [3 1 1])[[3 1 1] [1 2 1]]', 'my @a=[3,1],[1,2]; say @a.sort({ .push(1); .[0] }), @a';
}

{
    @out = ();
    my @a=3,1,2; out @a.min(:by({ $_++ })), @a;
    is @out.join('~'), '2[3 2 3]', 'my @a=3,1,2; say @a.min(:by({ $_++ })), @a';
}

{
    @out = ();
    my @a=3,1,2; my $m = @a.min({ $_++; -$_ }); $m = 7; out @a;
    is @out.join('~'), '[3 2 3]', 'my @a=3,1,2; my $m = @a.min({ $_++; -$_ }); $m = 7; say @a';
}

{
    @out = ();
    my @a=3,1,2; my $r=@a.classify({ $_++ }); out @a, $r;
    is @out.join('~'), '[4 2 3]{1 => [2], 2 => [3], 3 => [4]}', 'my @a=3,1,2; my $r=@a.classify({ $_++ }); say @a, $r';
}

{
    @out = ();
    my @a=3,1,2; out @a.classify({ $_++ }); out @a;
    is @out.join('~'), '{1 => [2], 2 => [3], 3 => [4]}~[4 2 3]', 'my @a=3,1,2; say @a.classify({ $_++ }); say @a';
}
