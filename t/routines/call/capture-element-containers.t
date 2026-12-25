use Test;

# A Capture holds the containers of what it captures: an element of an Array or
# a Hash (`\(@a[0])`, `\(|@a)`), also when it is reached through another
# subscript or a method (`@l[0][0] = 7`, `$p.value[0] = 7`).
plan 60;

is (do { my @o; my @i=1,2,3; my $c = \(@i[0]); $c[0]=7; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[7 2 3]"｣;
is (do { my @o; my %h=a=>1; my $c = \(%h<a>); $c[0]=7; @o.push: (%h).gist; @o.join("|") }).raku,
    Q｢"\{a => 7}"｣;
is (do { my @o; my @i=1,2,3; my $c = \(@i[5]); @o.push: (@i.elems).gist; $c[0]=7; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"3|[1 2 3 (Any) (Any) 7]"｣;
is (do { my @o; my %h=a=>1; my $c = \(%h<b>); @o.push: (%h).gist; $c[0]=7; @o.push: (%h).gist; @o.join("|") }).raku,
    Q｢"\{a => 1}|\{a => 1, b => 7}"｣;
is (do { my @o; my @i=1,2,3; my $c = \(:a(@i[0])); $c<a>=7; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[7 2 3]"｣;
is (do { my @o; my @i=1,2,3; my $c = \(@i[0,1]); @o.push: ($c).gist; try { $c[0][0]=7 }; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"\\((1, 2))|[7 2 3]"｣;
is (do { my @o; my @i=1,2,3; my $c = \(|@i); $c[0]=7; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[7 2 3]"｣;
is (do { my @o; my %h=a=>1; my $c = \(|%h); $c<a>=7; @o.push: (%h).gist; @o.join("|") }).raku,
    Q｢"\{a => 7}"｣;
is (do { my @o; my $x = 3; my @l = \($x),; @l[0][0]=7; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"7"｣;
is (do { my @o; my $x = 3; my @l = \(:$x),; @l[0]<x>=7; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"7"｣;
is (do { my @o; my $x = 3; my %l = a => \(:$x); %l<a><x>=7; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"7"｣;
is (do { my @o; my $x = 3; my %l = a => \($x); %l<a>[0]=7; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"7"｣;
is (do { my @o; my $x = 3; my @l; @l[0][1] = \($x); @l[0][1][0]=7; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"7"｣;
is (do { my @o; my $x = 3; my @l; @l[0][1] = \($x); @l[0][1][0]++; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"4"｣;
is (do { my @o; my $x = 3; my @l = \($x),; @l[0][0]++; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"4"｣;
is (do { my @o; my $x = 3; my @l = \($x),; @l[0][0] += 4; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"7"｣;
is (do { my @o; my $x = 3; my $c = \($x); $c[0]++; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"4"｣;
is (do { my @o; my $x = 3; my $c = \($x); $c[0] += 5; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"8"｣;
is (do { my @o; my $x = 3; my $c = \(:$x); $c<x> += 5; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"8"｣;
is (do { my @o; my $x = 3; my $p = (a => \($x)); $p.value[0] = 5; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"5"｣;
is (do { my @o; my $x = 3; my $p = (1, \($x)); $p[1][0] = 5; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"5"｣;
is (do { my @o; my $x = 3; class Row25 { has $.c }; my $o = Row25.new(c => \($x)); $o.c[0] = 5; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"5"｣;
is (do { my @o; my @x = 1,2; my @l = \(@x),; @l[0][0] = 5,6; @o.push: (@x).gist; @o.join("|") }).raku,
    Q｢"[5 6]"｣;
is (do { my @o; my @x = 1,2; my @l = \(@x),; @l[0][0][1] = 9; @o.push: (@x).gist; @o.join("|") }).raku,
    Q｢"[1 9]"｣;
is (do { my @o; my Int $x = 3; my @l = \($x),; try { @l[0][0] = "a" }; @o.push: ($!.^name).gist; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"X::TypeCheck::Assignment|3"｣;
is (do { my @o; my @i=1,2,3; my $c = \(@i[0]); @i[0]=8; @o.push: ($c).gist; @o.join("|") }).raku,
    Q｢"\\(8)"｣;
is (do { my @o; my @i=1,2,3; my $i = 0; my $c = \(@i[$i]); $c[0]=7; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[7 2 3]"｣;
is (do { my @o; my @i=[1,2],3; my $c = \(@i[0][1]); $c[0]=7; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[[1 7] 3]"｣;
is (do { my @o; my @i=1,2,3; sub f($x is rw) { $x = 9 }; my $c = \(@i[0]); f(|$c); @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[9 2 3]"｣;
is (do { my @o; my $x = 3; my @l = \($x),; my $y := @l[0][0]; $y = 5; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"5"｣;
is (do { my @o; my $x = 3; @o.push: ((\($x),)[0][0] = 5).gist; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"5|5"｣;
is (do { my @o; my %h=a=>1; my $c = \(|%h); @o.push: ($c).gist; @o.push: ($c.hash).gist; @o.push: ($c<a>).gist; @o.join("|") }).raku,
    Q｢"\\(:a(1))|Map.new((a => 1))|1"｣;
is (do { my @o; my %h=a=>1,b=>2; my $c = \(|%h); %h<a> = 5; @o.push: ($c<a>).gist; $c<b>++; @o.push: (%h).gist; @o.join("|") }).raku,
    Q｢"5|\{a => 5, b => 3}"｣;
is (do { my @o; my $x = 3; sub g(|c){ c[0].value=8 }; g((a=>$x)); @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"8"｣;
is (do { my @o; $_ = 3; my $c = \($_); $c[0] = 5; @o.push: $_; @o.join("|") }).raku,
    Q｢"5"｣;
is (do { my @o; my $x = 3; my %l; %l<a><b> = \($x); %l<a><b>[0]=7; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"7"｣;
is (do { my @o; my $x = 3; my %l; %l<a><b> = \(:$x); %l<a><b><x>=7; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"7"｣;
is (do { my @o; my @i=1,2; my $c = \(@i[0], 5); @o.push: ($c.list).gist; @o.push: ($c.elems).gist; @o.push: ($c.raku).gist; @o.join("|") }).raku,
    Q｢"(1 5)|2|\\(1, 5)"｣;
is (do { my @o; my @i=1,2; sub f($a, $b) { $a + $b }; @o.push: (f(|\(@i[0], @i[1]))).gist; @o.push: (f(|\(|@i))).gist; @o.join("|") }).raku,
    Q｢"3|3"｣;
is (do { my @o; my @i=1,2; my $c = \(|@i, 3); @i[0] = 9; @o.push: ($c).gist; @o.join("|") }).raku,
    Q｢"\\(9, 2, 3)"｣;
is (do { my @o; my int @i=1,2; my $c = \(|@i, @i[0]); @o.push: ($c).gist; @o.join("|") }).raku,
    Q｢"\\(1, 2, 1)"｣;
is (do { my @o; my @i=(a=>1),2; my $c = \(|@i); @o.push: ($c.raku).gist; @o.push: ($c.list.elems).gist; @o.join("|") }).raku,
    Q｢"\\(\"a\" => 1, 2)|2"｣;
is (do { my @o; my $l=(1,2,3); my $c = \(|$l); @o.push: ($c).gist; try { $c[0] = 5 }; @o.push: ($!.message).gist; @o.join("|") }).raku,
    Q｢"\\(1, 2, 3)|Cannot modify an immutable Int (1)"｣;
is (do { my @o; my @i=1,2,3; sub f(*@a) { @a[0] = 7 }; f(|\(|@i)); @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[1 2 3]"｣;
is (do { my @o; my @i=1,2,3; sub f($a is copy, *@) { $a = 7 }; f(|\(|@i)); @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[1 2 3]"｣;
is (do { my @o; my @i=1,2,3; my $c = \(@i[1]); @o.push: ($c eqv \(2)).gist; @o.push: ($c.raku).gist; @o.push: ($c.gist).gist; @o.push: ($c[0] + 1).gist; @o.join("|") }).raku,
    Q｢"True|\\(2)|\\(2)|3"｣;
is (do { my @o; my @i=1,2,3; my @j = \(@i[0]).list; @j[0] = 9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[1 2 3]"｣;
is (do { my @o; my @i=1,2,3; @o.push: (\(@i[7]).raku).gist; @o.push: (\(@i[7]).elems).gist; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"\\(Any)|1|[1 2 3]"｣;
is (do { my @o; my %h; @o.push: (\(%h<z>).raku).gist; @o.push: (%h).gist; sub f($x) { $x // "u" }; @o.push: (f(|\(%h<z>))).gist; @o.join("|") }).raku,
    Q｢"\\(Any)|\{}|u"｣;
is (do { my @o; my @i=1,2,3; my $c = \(@i[*-1]); $c[0] = 9; @o.push: (@i).gist; my $d = \(@i[1..2]); @o.push: ($d).gist; @o.join("|") }).raku,
    Q｢"[1 2 9]|\\((2, 9))"｣;
is (do { my @o; my @i=[1,2],[3,4]; my $c = \(@i[0;1]); try { $c[0] = 9 }; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[[1 9] [3 4]]"｣;
is (do { my @o; my @x = 1,2; my %l = a => \(@x); %l<a>[0][1] = 9; @o.push: (@x).gist; %l<a>[0].push(3); @o.push: (@x).gist; @o.join("|") }).raku,
    Q｢"[1 9]|[1 9 3]"｣;
is (do { my @o; my $x = 3; my @l = \($x),; @l[0][0] .= succ; @o.push: ($x).gist; @l[0][0] //= 1; @o.push: ($x).gist; @l[0][0] = Nil; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"4|4|(Any)"｣;
is (do { my @o; my $x = 3; my @l = \($x),; try { @l[0][0] := 5 }; @o.push: ($!.^name).gist; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"X::Bind|3"｣;
is (do { my @o; my @l = \(3),; try { @l[0][0] = 4 }; @o.push: ($!.message).gist; @o.join("|") }).raku,
    Q｢"Cannot modify an immutable Int (3)"｣;
is (do { my @o; my $x = 3; my @l = \($x),; try { @l[0][1] = 4 }; @o.push: ($!.message).gist; @o.join("|") }).raku,
    Q｢"Cannot modify an immutable Nil value"｣;
is (do { my @o; my $x = 3; my $c = \((b=>$x)); $c[0].value = 8; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"8"｣;
is (do { my @o; my %h; %h<a>[0] = \(1); try { %h<a>[0][0] := 5 }; @o.push: ($!.^name).gist; @o.push: (%h).gist; @o.join("|") }).raku,
    Q｢"X::Bind|\{a => [\\(1)]}"｣;
is (do { my @o; my @i=1,2,3; sub f(|c) { c[0]=7 }; f(@i[0]); @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[7 2 3]"｣;
is (do { my @o; my $x = 3; my @l = \($x),; for @l[0][0] { $_ = 8 }; @o.push: ($x).gist; sub f($y is rw) { $y = 4 }; f(@l[0][0]); @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"8|4"｣;
