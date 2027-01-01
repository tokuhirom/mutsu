use Test;

# `[&g]=`, `minmax=` and `OP=` on what a call answers: an Array takes the store
# itself, and one that a Scalar holds by assignment is left alone.

plan 53;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    sub add($p, $q) { $p + $q }; my $r = [8, 9]; @$r [&add]= 5; out $r;
    is @out.join('~'), '[7]', 'sub add($p, $q) { $p + $q }; my $r = [8, 9]; @$r [&add]= 5; say $r';
}

{
    @out = ();
    my $x = 3; $x [minmax]= 1, 7; out $x.raku;
    is @out.join('~'), '1..7', 'my $x = 3; $x [minmax]= 1, 7; say $x.raku';
}

{
    @out = ();
    my $x = 3; $x minmax= 1, 7; out $x.raku;
    is @out.join('~'), '1..7', 'my $x = 3; $x minmax= 1, 7; say $x.raku';
}

{
    @out = ();
    my $x = 3; $x minmax= 1; out $x.raku;
    is @out.join('~'), '1..3', 'my $x = 3; $x minmax= 1; say $x.raku';
}

{
    @out = ();
    my $x = 3; $x minmax= 1 minmax 9; out $x.raku;
    is @out.join('~'), '1..9', 'my $x = 3; $x minmax= 1 minmax 9; say $x.raku';
}

{
    @out = ();
    my @a = 3; @a[0] minmax= 1,7; out @a.raku;
    is @out.join('~'), '[1..7,]', 'my @a = 3; @a[0] minmax= 1,7; say @a.raku';
}

{
    @out = ();
    my $x = 3; out ($x minmax= 1, 7).raku;
    is @out.join('~'), '1..7', 'my $x = 3; say ($x minmax= 1, 7).raku';
}

{
    @out = ();
    my $x = 3; $x X= 1, 7; out $x.raku;
    is @out.join('~'), '7', 'my $x = 3; $x X= 1, 7; say $x.raku';
}

{
    @out = ();
    my $x = 3; $x X+= 1, 7; out $x.raku;
    is @out.join('~'), '11', 'my $x = 3; $x X+= 1, 7; say $x.raku';
}

{
    @out = ();
    sub add($p, $q) { $p + $q }; my $r = [8, 9]; $r[*] [&add]= 5; out $r;
    is @out.join('~'), '[7 (Any)]', 'sub add($p, $q) { $p + $q }; my $r = [8, 9]; $r[*] [&add]= 5; say $r';
}

{
    @out = ();
    sub add($p, $q) { $p + $q }; my $r = [8, 9]; @($r) [&add]= 5; out $r;
    is @out.join('~'), '[7]', 'sub add($p, $q) { $p + $q }; my $r = [8, 9]; @($r) [&add]= 5; say $r';
}

{
    @out = ();
    sub add($p, $q) { $p + $q }; my @r = 8, 9; @r [&add]= 5; out @r;
    is @out.join('~'), '[7]', 'sub add($p, $q) { $p + $q }; my @r = 8, 9; @r [&add]= 5; say @r';
}

{
    @out = ();
    sub add($p, $q) { $p + $q }; my %h = a=>1; %h<a> [&add]= 5; out %h;
    is @out.join('~'), '{a => 6}', 'sub add($p, $q) { $p + $q }; my %h = a=>1; %h<a> [&add]= 5; say %h';
}

{
    @out = ();
    sub add($p, $q) { $p + $q }; my $r = [8, 9]; sub g { $r }; g()[0] [&add]= 5; out $r;
    is @out.join('~'), '[13 9]', 'sub add($p, $q) { $p + $q }; my $r = [8, 9]; sub g { $r }; g()[0] [&add]= 5; say $r';
}

{
    @out = ();
    sub add($p, $q) { $p + $q }; my @g = 8, 9; sub g is raw { @g }; g() [&add]= 5; out @g;
    is @out.join('~'), '[7]', 'sub add($p, $q) { $p + $q }; my @g = 8, 9; sub g is raw { @g }; g() [&add]= 5; say @g';
}

{
    @out = ();
    sub add($p, $q) { $p + $q }; my $x = 1; sub g is raw { $x }; g() [&add]= 5; out $x;
    is @out.join('~'), '6', 'sub add($p, $q) { $p + $q }; my $x = 1; sub g is raw { $x }; g() [&add]= 5; say $x';
}

{
    @out = ();
    sub add($p, $q) { $p + $q }; my class C { has $.x is rw = 1; has @.l = 1,2 }; my $o = C.new; $o.x [&add]= 5; $o.l [&add]= 5; out $o;
    is @out.join('~'), 'C.new(x => 6, l => [7])', 'sub add($p, $q) { $p + $q }; my class C { has $.x is rw = 1; has @.l = 1,2 }; my $o = C.new; $o.x [&';
}

{
    @out = ();
    my &add = * + *; my $r = [8, 9]; @$r [&add]= 5; out $r;
    is @out.join('~'), '[7]', 'my &add = * + *; my $r = [8, 9]; @$r [&add]= 5; say $r';
}

{
    @out = ();
    my $r = [8, 9]; @$r [+]= 5; out $r;
    is @out.join('~'), '[7]', 'my $r = [8, 9]; @$r [+]= 5; say $r';
}

{
    @out = ();
    my $r = [8, 9]; @$r += 5; out $r;
    is @out.join('~'), '[7]', 'my $r = [8, 9]; @$r += 5; say $r';
}

{
    @out = ();
    my $r = [8, 9]; my $n=0; sub add($p, $q) { $p + $q }; (do { $n++; @$r }) [&add]= 5; out $r, $n;
    is @out.join('~'), '[7]1', 'my $r = [8, 9]; my $n=0; sub add($p, $q) { $p + $q }; (do { $n++; @$r }) [&add]= 5; say $r, $n';
}

{
    @out = ();
    sub add($p, $q) { $p + $q }; my $s = [8,9]; sub g is raw { $s }; g() [&add]= 5; out $s;
    is @out.join('~'), '7', 'sub add($p, $q) { $p + $q }; my $s = [8,9]; sub g is raw { $s }; g() [&add]= 5; say $s';
}

{
    @out = ();
    sub add($p, $q) { $p + $q }; my @a = 8,9; my $s = @a; sub g is raw { $s }; g() [&add]= 5; out $s, @a;
    is @out.join('~'), '7[8 9]', 'sub add($p, $q) { $p + $q }; my @a = 8,9; my $s = @a; sub g is raw { $s }; g() [&add]= 5; say $s, @a';
}

{
    @out = ();
    sub add($p, $q) { $p + $q }; my @a = 8,9; my $s; ($s, my $z) = (@a,1); sub g is raw { $s }; g() [&add]= 5; out $s, @a;
    is @out.join('~'), '7[8 9]', 'sub add($p, $q) { $p + $q }; my @a = 8,9; my $s; ($s, my $z) = (@a,1); sub g is raw { $s }; g() [&ad';
}

{
    @out = ();
    sub add($p, $q) { $p + $q }; my $s = {a=>1}; sub g is raw { $s }; g() [&add]= 5; out $s;
    is @out.join('~'), '6', 'sub add($p, $q) { $p + $q }; my $s = {a=>1}; sub g is raw { $s }; g() [&add]= 5; say $s';
}

{
    @out = ();
    sub add($p, $q) { b => $q }; my %s = a=>1; sub g is raw { %s }; g() [&add]= 5; out %s;
    is @out.join('~'), '{b => 5}', 'sub add($p, $q) { b => $q }; my %s = a=>1; sub g is raw { %s }; g() [&add]= 5; say %s';
}

{
    @out = ();
    sub add($p, $q) { $p + $q }; my @x = [8,9],1; sub g is raw { @x }; g()[0] [&add]= 5; out @x;
    is @out.join('~'), '[7 1]', 'sub add($p, $q) { $p + $q }; my @x = [8,9],1; sub g is raw { @x }; g()[0] [&add]= 5; say @x';
}

{
    @out = ();
    sub add($p, $q) { $p + $q }; my @x = [8,9],1; sub g is raw { @x[0] }; g() [&add]= 5; out @x;
    is @out.join('~'), '[7 1]', 'sub add($p, $q) { $p + $q }; my @x = [8,9],1; sub g is raw { @x[0] }; g() [&add]= 5; say @x';
}

{
    @out = ();
    sub add($p, $q) { $p + $q }; my @a=8,9; my @x = @a,1; sub g is raw { @x[0] }; g() [&add]= 5; out @x, @a;
    is @out.join('~'), '[7 1][8 9]', 'sub add($p, $q) { $p + $q }; my @a=8,9; my @x = @a,1; sub g is raw { @x[0] }; g() [&add]= 5; say @x,';
}

{
    @out = ();
    sub add($p, $q) { $p + $q }; my %x = k=>[8,9]; sub g is raw { %x<k> }; g() [&add]= 5; out %x;
    is @out.join('~'), '{k => 7}', 'sub add($p, $q) { $p + $q }; my %x = k=>[8,9]; sub g is raw { %x<k> }; g() [&add]= 5; say %x';
}

{
    @out = ();
    sub add($p, $q) { $p + $q }; my class C { has $.x is rw = [1,2] }; my $o = C.new; $o.x [&add]= 5; out $o;
    is @out.join('~'), 'C.new(x => 7)', 'sub add($p, $q) { $p + $q }; my class C { has $.x is rw = [1,2] }; my $o = C.new; $o.x [&add]= 5; sa';
}

{
    @out = ();
    sub add($p, $q) { $p + $q }; my class C { has $.x is rw }; my @a=8,9; my $o = C.new(x=>@a); $o.x [&add]= 5; out $o, @a;
    is @out.join('~'), 'C.new(x => 7)[8 9]', 'sub add($p, $q) { $p + $q }; my class C { has $.x is rw }; my @a=8,9; my $o = C.new(x=>@a); $o.x [&a';
}

{
    @out = ();
    sub add($p, $q) { $p + $q }; my class C { has $.x is rw }; my @a=8,9; my $o = C.new; $o.x = @a; $o.x [&add]= 5; out $o, @a;
    is @out.join('~'), 'C.new(x => 7)[8 9]', 'sub add($p, $q) { $p + $q }; my class C { has $.x is rw }; my @a=8,9; my $o = C.new; $o.x = @a; $o.x';
}

{
    @out = ();
    my &add = * + *; my @g = 4, 2; my $c = -> $i { @g }; $c(1) [&add]= 3; out @g;
    is @out.join('~'), '[5]', 'my &add = * + *; my @g = 4, 2; my $c = -> $i { @g }; $c(1) [&add]= 3; say @g';
}

{
    @out = ();
    my @a = 8,9; my $s = @a; sub g is raw { $s }; g() += 5; out $s, @a;
    is @out.join('~'), '7[8 9]', 'my @a = 8,9; my $s = @a; sub g is raw { $s }; g() += 5; say $s, @a';
}

{
    @out = ();
    my @a = 8,9; my $s = @a; sub g is raw { $s }; g() = 5; out $s, @a;
    is @out.join('~'), '5[8 9]', 'my @a = 8,9; my $s = @a; sub g is raw { $s }; g() = 5; say $s, @a';
}

{
    @out = ();
    my @a = 8,9; my $s = @a; sub g is raw { $s }; g() [+]= 5; out $s, @a;
    is @out.join('~'), '7[8 9]', 'my @a = 8,9; my $s = @a; sub g is raw { $s }; g() [+]= 5; say $s, @a';
}

{
    @out = ();
    my @a = 8,9; my $s = @a; my &add = * + *; $s [&add]= 5; out $s, @a;
    is @out.join('~'), '7[8 9]', 'my @a = 8,9; my $s = @a; my &add = * + *; $s [&add]= 5; say $s, @a';
}

{
    @out = ();
    my @a = 8,9; my $s = @a; my &h = -> \x,$y {$y}; h($s,1); $s = 5; out $s, @a;
    is @out.join('~'), '5[8 9]', 'my @a = 8,9; my $s = @a; my &h = -> \\x,$y {$y}; h($s,1); $s = 5; say $s, @a';
}

{
    @out = ();
    my @a = 8,9; my $s = @a; my &h = -> \x,$y {x = $y}; h($s,1); out $s, @a;
    is @out.join('~'), '1[8 9]', 'my @a = 8,9; my $s = @a; my &h = -> \\x,$y {x = $y}; h($s,1); say $s, @a';
}

{
    @out = ();
    my @a = 8,9; my $s = @a; sub g is raw { $s }; my $t := g(); my &h = -> \x,$y {$y}; h($t,1); $t = 5; out $s, @a;
    is @out.join('~'), '5[8 9]', 'my @a = 8,9; my $s = @a; sub g is raw { $s }; my $t := g(); my &h = -> \\x,$y {$y}; h($t,1); $t = 5; ';
}

{
    @out = ();
    my @a = 8,9; my $s = @a; sub g is raw { $s }; my $t := g(); $t = 5; out $s, @a;
    is @out.join('~'), '5[8 9]', 'my @a = 8,9; my $s = @a; sub g is raw { $s }; my $t := g(); $t = 5; say $s, @a';
}

{
    @out = ();
    my %a = a=>1; my $s = %a; sub g is raw { $s }; g() += 5; out $s, %a;
    is @out.join('~'), '6{a => 1}', 'my %a = a=>1; my $s = %a; sub g is raw { $s }; g() += 5; say $s, %a';
}

{
    @out = ();
    my @a = 8,9; my $s = @a; sub g is raw { $s }; g() .= elems; out $s, @a;
    is @out.join('~'), '2[8 9]', 'my @a = 8,9; my $s = @a; sub g is raw { $s }; g() .= elems; say $s, @a';
}

{
    @out = ();
    my @a = 8,9; my $s = @a; sub g is raw { $s }; g() //= 5; out $s, @a;
    is @out.join('~'), '[8 9][8 9]', 'my @a = 8,9; my $s = @a; sub g is raw { $s }; g() //= 5; say $s, @a';
}

{
    @out = ();
    my @a = 8,9; my $s = @a; sub g is raw { $s }; g() &&= 5; out $s, @a;
    is @out.join('~'), '5[8 9]', 'my @a = 8,9; my $s = @a; sub g is raw { $s }; g() &&= 5; say $s, @a';
}

{
    @out = ();
    my @a = 8,9; my $s = @a; sub g is raw { $s }; g()[0] += 5; out $s, @a;
    is @out.join('~'), '[13 9][13 9]', 'my @a = 8,9; my $s = @a; sub g is raw { $s }; g()[0] += 5; say $s, @a';
}

{
    @out = ();
    my @a = 8,9; my @b = @a, 1; sub g is raw { @b[0] }; g() += 5; out @b, @a;
    is @out.join('~'), '[7 1][8 9]', 'my @a = 8,9; my @b = @a, 1; sub g is raw { @b[0] }; g() += 5; say @b, @a';
}

{
    @out = ();
    my @a = 8,9; my @b = @a, 1; sub g is raw { @b }; g()[0] += 5; out @b, @a;
    is @out.join('~'), '[7 1][8 9]', 'my @a = 8,9; my @b = @a, 1; sub g is raw { @b }; g()[0] += 5; say @b, @a';
}

{
    @out = ();
    my @a = 8,9; my @b; @b[0] = @a; sub g is raw { @b }; g()[0] += 5; out @b, @a;
    is @out.join('~'), '[7][8 9]', 'my @a = 8,9; my @b; @b[0] = @a; sub g is raw { @b }; g()[0] += 5; say @b, @a';
}

{
    @out = ();
    my @a = 8,9; my %b; %b<x> = @a; sub g is raw { %b<x> }; g() += 5; out %b, @a;
    is @out.join('~'), '{x => 7}[8 9]', 'my @a = 8,9; my %b; %b<x> = @a; sub g is raw { %b<x> }; g() += 5; say %b, @a';
}

{
    @out = ();
    my @a = 8,9; my class C { has $.x is rw }; my $o = C.new; $o.x = @a; $o.x += 5; out $o, @a;
    is @out.join('~'), 'C.new(x => 7)[8 9]', 'my @a = 8,9; my class C { has $.x is rw }; my $o = C.new; $o.x = @a; $o.x += 5; say $o, @a';
}

{
    @out = ();
    my @a = 8,9; my class C { has $.x is rw }; my $o = C.new; $o.x = @a; sub g { $o }; g().x += 5; out $o, @a;
    is @out.join('~'), 'C.new(x => 7)[8 9]', 'my @a = 8,9; my class C { has $.x is rw }; my $o = C.new; $o.x = @a; sub g { $o }; g().x += 5; say $';
}
