use Test;

# A store through the subscripts of what a method or routine answers reaches its container.

plan 73;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    my class A { method m(@x) { @x }; method h(%x) { %x }; method r(@x) is rw { @x } }; my %h = a=>1,b=>2; my @a = 1,2,3; A.m(@a)[1] = 7; out @a, %h;
    is @out.join('~'), '[1 7 3]{a => 1, b => 2}', 'my class A { method m(@x) { @x }; method h(%x) { %x }; method r(@x) is rw { @x } }; my %h = a=>1,b=>';
}

{
    @out = ();
    my class A { method m(@x) { @x }; method h(%x) { %x }; method r(@x) is rw { @x } }; my %h = a=>1,b=>2; my @a = 1,2,3; A.m(@a)[1]++; out @a, %h;
    is @out.join('~'), '[1 3 3]{a => 1, b => 2}', 'my class A { method m(@x) { @x }; method h(%x) { %x }; method r(@x) is rw { @x } }; my %h = a=>1,b=>';
}

{
    @out = ();
    my class A { method m(@x) { @x }; method h(%x) { %x }; method r(@x) is rw { @x } }; my %h = a=>1,b=>2; my @a = 1,2,3; A.m([1,2])[1] = 7; out @a, %h;
    is @out.join('~'), '[1 2 3]{a => 1, b => 2}', 'my class A { method m(@x) { @x }; method h(%x) { %x }; method r(@x) is rw { @x } }; my %h = a=>1,b=>';
}

{
    @out = ();
    my class A { method m(@x) { @x }; method h(%x) { %x }; method r(@x) is rw { @x } }; my %h = a=>1,b=>2; my @a = 1,2,3; my $o = A.new; $o.m(@a)[1] = 7; out @a, %h;
    is @out.join('~'), '[1 7 3]{a => 1, b => 2}', 'my class A { method m(@x) { @x }; method h(%x) { %x }; method r(@x) is rw { @x } }; my %h = a=>1,b=>';
}

{
    @out = ();
    my class A { method m(@x) { @x }; method h(%x) { %x }; method r(@x) is rw { @x } }; my %h = a=>1,b=>2; my @a = 1,2,3; A.m(@a).[1] = 7; out @a, %h;
    is @out.join('~'), '[1 7 3]{a => 1, b => 2}', 'my class A { method m(@x) { @x }; method h(%x) { %x }; method r(@x) is rw { @x } }; my %h = a=>1,b=>';
}

{
    @out = ();
    my class A { method m(@x) { @x }; method h(%x) { %x }; method r(@x) is rw { @x } }; my %h = a=>1,b=>2; my @a = 1,2,3; A.m(@a)[0,1] = 7,8; out @a, %h;
    is @out.join('~'), '[7 8 3]{a => 1, b => 2}', 'my class A { method m(@x) { @x }; method h(%x) { %x }; method r(@x) is rw { @x } }; my %h = a=>1,b=>';
}

{
    @out = ();
    my class A { method m(@x) { @x }; method h(%x) { %x }; method r(@x) is rw { @x } }; my %h = a=>1,b=>2; my @a = 1,2,3; A.h(%h)<a> = 7; out @a, %h;
    is @out.join('~'), '[1 2 3]{a => 7, b => 2}', 'my class A { method m(@x) { @x }; method h(%x) { %x }; method r(@x) is rw { @x } }; my %h = a=>1,b=>';
}

{
    @out = ();
    my class A { method m(@x) { @x }; method h(%x) { %x }; method r(@x) is rw { @x } }; my %h = a=>1,b=>2; my @a = 1,2,3; A.h(%h)<a b> = 7,8; out @a, %h;
    is @out.join('~'), '[1 2 3]{a => 7, b => 8}', 'my class A { method m(@x) { @x }; method h(%x) { %x }; method r(@x) is rw { @x } }; my %h = a=>1,b=>';
}

{
    @out = ();
    my class A { method m(@x) { @x }; method h(%x) { %x }; method r(@x) is rw { @x } }; my %h = a=>1,b=>2; my @a = 1,2,3; A.m(@a)[1] += 7; out @a, %h;
    is @out.join('~'), '[1 9 3]{a => 1, b => 2}', 'my class A { method m(@x) { @x }; method h(%x) { %x }; method r(@x) is rw { @x } }; my %h = a=>1,b=>';
}

{
    @out = ();
    my class A { method m(@x) { @x }; method h(%x) { %x }; method r(@x) is rw { @x } }; my %h = a=>1,b=>2; my @a = 1,2,3; A.r(@a)[1] = 7; out @a, %h;
    is @out.join('~'), '[1 7 3]{a => 1, b => 2}', 'my class A { method m(@x) { @x }; method h(%x) { %x }; method r(@x) is rw { @x } }; my %h = a=>1,b=>';
}

{
    @out = ();
    my class A { method m(@x) { @x }; method h(%x) { %x }; method r(@x) is rw { @x } }; my %h = a=>1,b=>2; my @a = 1,2,3; A.r(@a) = 7,8; out @a, %h;
    is @out.join('~'), '[7 8]{a => 1, b => 2}', 'my class A { method m(@x) { @x }; method h(%x) { %x }; method r(@x) is rw { @x } }; my %h = a=>1,b=>';
}

{
    @out = ();
    my class A { method m(@x) { @x }; method h(%x) { %x }; method r(@x) is rw { @x } }; my %h = a=>1,b=>2; my @a = 1,2,3; A.r(@a).[0] := 3; out @a, %h;
    is @out.join('~'), '[3 2 3]{a => 1, b => 2}', 'my class A { method m(@x) { @x }; method h(%x) { %x }; method r(@x) is rw { @x } }; my %h = a=>1,b=>';
}

{
    @out = ();
    my class A { method m(@x) { @x } }; my $a = [1,2]; A.m($a)[1] = 7; out $a;
    is @out.join('~'), '[1 7]', 'my class A { method m(@x) { @x } }; my $a = [1,2]; A.m($a)[1] = 7; say $a';
}

{
    @out = ();
    my class A { method m($x) { $x } }; my $a = [1,2]; A.m($a)[1] = 7; out $a;
    is @out.join('~'), '[1 7]', 'my class A { method m($x) { $x } }; my $a = [1,2]; A.m($a)[1] = 7; say $a';
}

{
    @out = ();
    my class A { method m($x) { $x } }; my $a; try A.m($a)[1] = 7; out $!.defined, $a;
    is @out.join('~'), 'True(Any)', 'my class A { method m($x) { $x } }; my $a; try A.m($a)[1] = 7; say $!.defined, $a';
}

{
    @out = ();
    my class A { method m($x is rw) is rw { $x } }; my $a; A.m($a)[1] = 7; out $a;
    is @out.join('~'), '[(Any) 7]', 'my class A { method m($x is rw) is rw { $x } }; my $a; A.m($a)[1] = 7; say $a';
}

{
    @out = ();
    my class A { method m($x is rw) is rw { $x } }; my %h; A.m(%h<a>)<b> = 7; out %h;
    is @out.join('~'), '{a => {b => 7}}', 'my class A { method m($x is rw) is rw { $x } }; my %h; A.m(%h<a>)<b> = 7; say %h';
}

{
    @out = ();
    my class A { method m($x is raw) { $x } }; my $a; try A.m($a)[1] = 7; out $!.defined, $a;
    is @out.join('~'), 'True(Any)', 'my class A { method m($x is raw) { $x } }; my $a; try A.m($a)[1] = 7; say $!.defined, $a';
}

{
    @out = ();
    my class A { method m(\x) is raw { x } }; my $a; A.m($a)[1] = 7; out $a;
    is @out.join('~'), '[(Any) 7]', 'my class A { method m(\\x) is raw { x } }; my $a; A.m($a)[1] = 7; say $a';
}

{
    @out = ();
    my class A { method m(\x) is raw { x } }; my $a; A.m($a)<k> = 7; out $a;
    is @out.join('~'), '{k => 7}', 'my class A { method m(\\x) is raw { x } }; my $a; A.m($a)<k> = 7; say $a';
}

{
    @out = ();
    my class A { method m($r is raw, $v) is raw { $r = $v; $r } }; my $r; A.m($r, {b => 1})<a> = 2; out $r;
    is @out.join('~'), '{a => 2, b => 1}', 'my class A { method m($r is raw, $v) is raw { $r = $v; $r } }; my $r; A.m($r, {b => 1})<a> = 2; say ';
}

{
    @out = ();
    my class A { my %c; method c($k) { %c{$k} //= {} }; method all { %c } }; A.c("x")<y> = 1; A.c("x")<z> = 2; out A.all;
    is @out.join('~'), '{x => {y => 1, z => 2}}', 'my class A { my %c; method c($k) { %c{$k} //= {} }; method all { %c } }; A.c("x")<y> = 1; A.c("x")<z';
}

{
    @out = ();
    my class A { my @c; method c(Int $i) { @c }; method all { @c } }; A.c(1)[2] = 1; out A.all;
    is @out.join('~'), '[(Any) (Any) 1]', 'my class A { my @c; method c(Int $i) { @c }; method all { @c } }; A.c(1)[2] = 1; say A.all';
}

{
    @out = ();
    my @a = 1,2; out (@a.self[1] = 7); out @a;
    is @out.join('~'), '7~[1 7]', 'my @a = 1,2; say (@a.self[1] = 7); say @a';
}

{
    @out = ();
    my @a = 1,2; sub f(@x) { @x[0,1] }; f(@a)[0] = 9; out @a;
    is @out.join('~'), '[9 2]', 'my @a = 1,2; sub f(@x) { @x[0,1] }; f(@a)[0] = 9; say @a';
}

{
    @out = ();
    my %h = a=>1,b=>2; sub f(%x) { %x<a b> }; f(%h)[0] = 9; out %h;
    is @out.join('~'), '{a => 9, b => 2}', 'my %h = a=>1,b=>2; sub f(%x) { %x<a b> }; f(%h)[0] = 9; say %h';
}

{
    @out = ();
    my @a = 1,2; sub f($x) { $x[0,1] }; f(@a)[0] = 9; out @a;
    is @out.join('~'), '[9 2]', 'my @a = 1,2; sub f($x) { $x[0,1] }; f(@a)[0] = 9; say @a';
}

{
    @out = ();
    my @a = 1,2,3; sub f(@x) { @x[1..*] }; my @b = f(@a); @b[0] = 9; out @a, @b;
    is @out.join('~'), '[1 2 3][9 3]', 'my @a = 1,2,3; sub f(@x) { @x[1..*] }; my @b = f(@a); @b[0] = 9; say @a, @b';
}

{
    @out = ();
    my @a = 1,2,3; sub f(@x) { @x[1..*] }; my $b = f(@a); @a[1] = 9; out $b;
    is @out.join('~'), '(9 3)', 'my @a = 1,2,3; sub f(@x) { @x[1..*] }; my $b = f(@a); @a[1] = 9; say $b';
}

{
    @out = ();
    my @a = 1,2,3; sub f(@x) { @x[1..*] }; for f(@a) { $_++ }; out @a;
    is @out.join('~'), '[1 3 4]', 'my @a = 1,2,3; sub f(@x) { @x[1..*] }; for f(@a) { $_++ }; say @a';
}

{
    @out = ();
    my @a = 1,2,3; sub f(@x is copy) { @x[0,1] }; for f(@a) { $_++ }; out @a;
    is @out.join('~'), '[1 2 3]', 'my @a = 1,2,3; sub f(@x is copy) { @x[0,1] }; for f(@a) { $_++ }; say @a';
}

{
    @out = ();
    my @a = [1,2],[3,4]; out @a.map(-> @x { @x[0,1] }).raku;
    is @out.join('~'), '((1, 2), (3, 4)).Seq', 'my @a = [1,2],[3,4]; say @a.map(-> @x { @x[0,1] }).raku';
}

{
    @out = ();
    my @a = 1,2,3; my &f = -> @x { @x[0,1] }; f(@a)[1] = 7; out @a;
    is @out.join('~'), '[1 7 3]', 'my @a = 1,2,3; my &f = -> @x { @x[0,1] }; f(@a)[1] = 7; say @a';
}

{
    @out = ();
    my @a = 1,2,3; sub f(*@x) { @x[0,1] }; f(@a)[1] = 7; out @a;
    is @out.join('~'), '[1 2 3]', 'my @a = 1,2,3; sub f(*@x) { @x[0,1] }; f(@a)[1] = 7; say @a';
}

{
    @out = ();
    my @a = 1,2,3; sub f(@x) { return @x[0,1] }; f(@a)[1] = 7; out @a;
    is @out.join('~'), '[1 7 3]', 'my @a = 1,2,3; sub f(@x) { return @x[0,1] }; f(@a)[1] = 7; say @a';
}

{
    @out = ();
    my @a = 1,2,3; sub f(@x) { if 1 { @x[0,1] } }; f(@a)[1] = 7; out @a;
    is @out.join('~'), '[1 7 3]', 'my @a = 1,2,3; sub f(@x) { if 1 { @x[0,1] } }; f(@a)[1] = 7; say @a';
}

{
    @out = ();
    my class A { method m(@x) { @x[0,1] } }; my @a = 1,2,3; A.m(@a)[1] = 7; out @a;
    is @out.join('~'), '[1 7 3]', 'my class A { method m(@x) { @x[0,1] } }; my @a = 1,2,3; A.m(@a)[1] = 7; say @a';
}

{
    @out = ();
    sub f((@x, $y)) { @x[0,1] }; my @a = 1,2; f((@a, 1))[1] = 7; out @a;
    is @out.join('~'), '[1 7]', 'sub f((@x, $y)) { @x[0,1] }; my @a = 1,2; f((@a, 1))[1] = 7; say @a';
}

{
    @out = ();
    sub f(@x) { @x[0,1] }; out f((1,2)).raku; out f([1,2]).raku; try { f((1,2))[0] = 3 }; out $!.defined;
    is @out.join('~'), '(1, 2)~(1, 2)~True', 'sub f(@x) { @x[0,1] }; say f((1,2)).raku; say f([1,2]).raku; try { f((1,2))[0] = 3 }; say $!.defined';
}

{
    @out = ();
    sub f(@x) { @x[0,5] }; my @a = 1,2; out f(@a).raku; out @a.raku;
    is @out.join('~'), '(1, Any)~[1, 2]', 'sub f(@x) { @x[0,5] }; my @a = 1,2; say f(@a).raku; say @a.raku';
}

{
    @out = ();
    sub f(%x) { %x<a z> }; my %a = a=>1; out f(%a).raku; out %a.raku;
    is @out.join('~'), '(1, Any)~{:a(1)}', 'sub f(%x) { %x<a z> }; my %a = a=>1; say f(%a).raku; say %a.raku';
}

{
    @out = ();
    my @a = [1,2],[3,4]; @a.grep(*[0] > 1)[0][1] = 9; out @a;
    is @out.join('~'), '[[1 2] [3 9]]', 'my @a = [1,2],[3,4]; @a.grep(*[0] > 1)[0][1] = 9; say @a';
}

{
    @out = ();
    my @a = [1,2],[3,4]; @a.grep(*[0] > 1)[0][5] = 9; out @a;
    is @out.join('~'), '[[1 2] [3 4 (Any) (Any) (Any) 9]]', 'my @a = [1,2],[3,4]; @a.grep(*[0] > 1)[0][5] = 9; say @a';
}

{
    @out = ();
    my @a = [1,2],[3,4]; @a.head(1)[0][1] = 9; out @a;
    is @out.join('~'), '[[1 9] [3 4]]', 'my @a = [1,2],[3,4]; @a.head(1)[0][1] = 9; say @a';
}

{
    @out = ();
    my @a = [1,2],[3,4]; try @a.head(1)[3][1] = 9; out $!.defined, @a;
    is @out.join('~'), 'True[[1 2] [3 4]]', 'my @a = [1,2],[3,4]; try @a.head(1)[3][1] = 9; say $!.defined, @a';
}

{
    @out = ();
    my @a = [1,2],[3,4]; @a.map({ $_ })[1][1] = 9; out @a;
    is @out.join('~'), '[[1 2] [3 9]]', 'my @a = [1,2],[3,4]; @a.map({ $_ })[1][1] = 9; say @a';
}

{
    @out = ();
    my @a = [1,2],[3,4]; @a.rotate(1)[0][1] = 9; out @a;
    is @out.join('~'), '[[1 2] [3 9]]', 'my @a = [1,2],[3,4]; @a.rotate(1)[0][1] = 9; say @a';
}

{
    @out = ();
    my @a = [1,2],[3,4]; @a.first(*[0] > 1)[1] = 9; out @a;
    is @out.join('~'), '[[1 2] [3 9]]', 'my @a = [1,2],[3,4]; @a.first(*[0] > 1)[1] = 9; say @a';
}

{
    @out = ();
    my @a = [[1],2],[3,4]; @a.first(*[0])[0][0] = 9; out @a;
    is @out.join('~'), '[[[9] 2] [3 4]]', 'my @a = [[1],2],[3,4]; @a.first(*[0])[0][0] = 9; say @a';
}

{
    @out = ();
    my @a = [1,2],[3,4]; @a.splice(0,1)[0][1] = 9; out @a;
    is @out.join('~'), '[[3 4]]', 'my @a = [1,2],[3,4]; @a.splice(0,1)[0][1] = 9; say @a';
}

{
    @out = ();
    my @a = [1,2],[3,4]; @a.sort({ -$_[0] })[0][1] = 9; out @a;
    is @out.join('~'), '[[1 2] [3 9]]', 'my @a = [1,2],[3,4]; @a.sort({ -$_[0] })[0][1] = 9; say @a';
}

{
    @out = ();
    my %h = a=>{b=>1}; %h.AT-KEY("a")<b> = 3; out %h;
    is @out.join('~'), '{a => {b => 3}}', 'my %h = a=>{b=>1}; %h.AT-KEY("a")<b> = 3; say %h';
}

{
    @out = ();
    my %h; %h.AT-KEY("a")<b> = 3; out %h;
    is @out.join('~'), '{a => {b => 3}}', 'my %h; %h.AT-KEY("a")<b> = 3; say %h';
}

{
    @out = ();
    my %h; %h.AT-KEY("a")<b><c> = 3; out %h;
    is @out.join('~'), '{a => {b => {c => 3}}}', 'my %h; %h.AT-KEY("a")<b><c> = 3; say %h';
}

{
    @out = ();
    my $s = "abc"; try $s.comb(1)[0][0] = 3; out $!.defined;
    is @out.join('~'), 'True', 'my $s = "abc"; try $s.comb(1)[0][0] = 3; say $!.defined';
}

{
    @out = ();
    my class A { method m($x) { Nil } }; try A.m(1)[1][1] = 3; out $!.defined;
    is @out.join('~'), 'True', 'my class A { method m($x) { Nil } }; try A.m(1)[1][1] = 3; say $!.defined';
}

{
    @out = ();
    my class A { method m($x) { Any } }; try A.m(1)[1][1] = 3; out $!.defined;
    is @out.join('~'), 'True', 'my class A { method m($x) { Any } }; try A.m(1)[1][1] = 3; say $!.defined';
}

{
    @out = ();
    my class A { has %.h; method m($k) { %!h{$k} } }; my $a = A.new(h=>{a=>{}}); $a.m("a")<b><c> = 3; out $a.h;
    is @out.join('~'), '{a => {b => {c => 3}}}', 'my class A { has %.h; method m($k) { %!h{$k} } }; my $a = A.new(h=>{a=>{}}); $a.m("a")<b><c> = 3; sa';
}

{
    @out = ();
    my class A { has %.h; method m($k) { %!h{$k} } }; my $a = A.new; try $a.m("a")<b><c> = 3; out $!.defined, $a.h;
    is @out.join('~'), 'True{}', 'my class A { has %.h; method m($k) { %!h{$k} } }; my $a = A.new; try $a.m("a")<b><c> = 3; say $!.def';
}

{
    @out = ();
    my class A { has %.h; method m($k) { %!h } }; my $a = A.new; $a.m("a")<b><c>[1] = 3; out $a.h;
    is @out.join('~'), '{b => {c => [(Any) 3]}}', 'my class A { has %.h; method m($k) { %!h } }; my $a = A.new; $a.m("a")<b><c>[1] = 3; say $a.h';
}

{
    @out = ();
    my class A { has %.h; method m($k) { %!h } }; my $a = A.new; $a.m("a")<b><c>.push(3); out $a.h;
    is @out.join('~'), '{b => {c => [3]}}', 'my class A { has %.h; method m($k) { %!h } }; my $a = A.new; $a.m("a")<b><c>.push(3); say $a.h';
}

{
    @out = ();
    my class A { has %.h; method m($k) { %!h } }; my $a = A.new; $a.m("a")<b><c>++; out $a.h;
    is @out.join('~'), '{b => {c => 1}}', 'my class A { has %.h; method m($k) { %!h } }; my $a = A.new; $a.m("a")<b><c>++; say $a.h';
}

{
    @out = ();
    my class A { has %.h; method m($k) { %!h } }; my $a = A.new; $a.m("a")<b><c d> = 1,2; out $a.h;
    is @out.join('~'), '{b => {c => 1, d => 2}}', 'my class A { has %.h; method m($k) { %!h } }; my $a = A.new; $a.m("a")<b><c d> = 1,2; say $a.h';
}

{
    @out = ();
    my class A { has %.h; method m($k) { %!h } }; my $a = A.new; $a.m("a")<b><c> ||= 4; $a.m("a")<b><c> += 4; out $a.h;
    is @out.join('~'), '{b => {c => 8}}', 'my class A { has %.h; method m($k) { %!h } }; my $a = A.new; $a.m("a")<b><c> ||= 4; $a.m("a")<b><c> ';
}

{
    @out = ();
    my class A { has $.n = 0; has @.l; method m($k) { $!n++; @!l } }; my $a = A.new; $a.m("a")[1][1] = 4; out $a.l, $a.n;
    is @out.join('~'), '[(Any) [(Any) 4]]1', 'my class A { has $.n = 0; has @.l; method m($k) { $!n++; @!l } }; my $a = A.new; $a.m("a")[1][1] = 4';
}

{
    @out = ();
    my class A { has @.l = [1,2],[3,4]; has %.h = a=>{b=>1},c=>[5,6]; has $.s is rw = [7,8]; method m(@x) { @x }; method hh(%x) { %x }; method e($i) is rw { @!l[$i] }; method r($k) is rw { %!h{$k} }; method me { self } }; my $o = A.new; my @a = [1,2],[3,4]; my %h = a=>{b=>1},c=>[5,6]; sub fa(@x) { @x }; sub fr($x is rw) is rw { $x }; my @os = A.new, A.new; A.m(@a)[3][1] = 2; out @a, %h, $o.l, $o.h, $o.s, @os[1].l;
    is @out.join('~'), '[[1 2] [3 4] (Any) [(Any) 2]]{a => {b => 1}, c => [5 6]}[[1 2] [3 4]]{a => {b => 1}, c => [5 6]}[7 8][[1 2] [3 4]]', 'my class A { has @.l = [1,2],[3,4]; has %.h = a=>{b=>1},c=>[5,6]; has $.s is rw = [7,8]; method m(@x';
}

{
    @out = ();
    my class A { has @.l = [1,2],[3,4]; has %.h = a=>{b=>1},c=>[5,6]; has $.s is rw = [7,8]; method m(@x) { @x }; method hh(%x) { %x }; method e($i) is rw { @!l[$i] }; method r($k) is rw { %!h{$k} }; method me { self } }; my $o = A.new; my @a = [1,2],[3,4]; my %h = a=>{b=>1},c=>[5,6]; sub fa(@x) { @x }; sub fr($x is rw) is rw { $x }; my @os = A.new, A.new; $o.m(@a)[3][1] = 2; out @a, %h, $o.l, $o.h, $o.s, @os[1].l;
    is @out.join('~'), '[[1 2] [3 4] (Any) [(Any) 2]]{a => {b => 1}, c => [5 6]}[[1 2] [3 4]]{a => {b => 1}, c => [5 6]}[7 8][[1 2] [3 4]]', 'my class A { has @.l = [1,2],[3,4]; has %.h = a=>{b=>1},c=>[5,6]; has $.s is rw = [7,8]; method m(@x';
}

{
    @out = ();
    my class A { has @.l = [1,2],[3,4]; has %.h = a=>{b=>1},c=>[5,6]; has $.s is rw = [7,8]; method m(@x) { @x }; method hh(%x) { %x }; method e($i) is rw { @!l[$i] }; method r($k) is rw { %!h{$k} }; method me { self } }; my $o = A.new; my @a = [1,2],[3,4]; my %h = a=>{b=>1},c=>[5,6]; sub fa(@x) { @x }; sub fr($x is rw) is rw { $x }; my @os = A.new, A.new; fa(@a)[3][1] = 2; out @a, %h, $o.l, $o.h, $o.s, @os[1].l;
    is @out.join('~'), '[[1 2] [3 4] (Any) [(Any) 2]]{a => {b => 1}, c => [5 6]}[[1 2] [3 4]]{a => {b => 1}, c => [5 6]}[7 8][[1 2] [3 4]]', 'my class A { has @.l = [1,2],[3,4]; has %.h = a=>{b=>1},c=>[5,6]; has $.s is rw = [7,8]; method m(@x';
}

{
    @out = ();
    my class A { has @.l = [1,2],[3,4]; has %.h = a=>{b=>1},c=>[5,6]; has $.s is rw = [7,8]; method m(@x) { @x }; method hh(%x) { %x }; method e($i) is rw { @!l[$i] }; method r($k) is rw { %!h{$k} }; method me { self } }; my $o = A.new; my @a = [1,2],[3,4]; my %h = a=>{b=>1},c=>[5,6]; sub fa(@x) { @x }; sub fr($x is rw) is rw { $x }; my @os = A.new, A.new; $o.e(0)[3][1] = 2; out @a, %h, $o.l, $o.h, $o.s, @os[1].l;
    is @out.join('~'), '[[1 2] [3 4]]{a => {b => 1}, c => [5 6]}[[1 2 (Any) [(Any) 2]] [3 4]]{a => {b => 1}, c => [5 6]}[7 8][[1 2] [3 4]]', 'my class A { has @.l = [1,2],[3,4]; has %.h = a=>{b=>1},c=>[5,6]; has $.s is rw = [7,8]; method m(@x';
}

{
    @out = ();
    my class A { has @.l = [1,2],[3,4]; has %.h = a=>{b=>1},c=>[5,6]; has $.s is rw = [7,8]; method m(@x) { @x }; method hh(%x) { %x }; method e($i) is rw { @!l[$i] }; method r($k) is rw { %!h{$k} }; method me { self } }; my $o = A.new; my @a = [1,2],[3,4]; my %h = a=>{b=>1},c=>[5,6]; sub fa(@x) { @x }; sub fr($x is rw) is rw { $x }; my @os = A.new, A.new; (1 ?? $o.l !! @a)[3][1] = 2; out @a, %h, $o.l, $o.h, $o.s, @os[1].l;
    is @out.join('~'), '[[1 2] [3 4]]{a => {b => 1}, c => [5 6]}[[1 2] [3 4] (Any) [(Any) 2]]{a => {b => 1}, c => [5 6]}[7 8][[1 2] [3 4]]', 'my class A { has @.l = [1,2],[3,4]; has %.h = a=>{b=>1},c=>[5,6]; has $.s is rw = [7,8]; method m(@x';
}

{
    @out = ();
    my class A { has @.l = [1,2],[3,4]; has %.h = a=>{b=>1},c=>[5,6]; has $.s is rw = [7,8]; method m(@x) { @x }; method hh(%x) { %x }; method e($i) is rw { @!l[$i] }; method r($k) is rw { %!h{$k} }; method me { self } }; my $o = A.new; my @a = [1,2],[3,4]; my %h = a=>{b=>1},c=>[5,6]; sub fa(@x) { @x }; sub fr($x is rw) is rw { $x }; my @os = A.new, A.new; A.hh(%h)<c>[3][1] = 2; out @a, %h, $o.l, $o.h, $o.s, @os[1].l;
    is @out.join('~'), '[[1 2] [3 4]]{a => {b => 1}, c => [5 6 (Any) [(Any) 2]]}[[1 2] [3 4]]{a => {b => 1}, c => [5 6]}[7 8][[1 2] [3 4]]', 'my class A { has @.l = [1,2],[3,4]; has %.h = a=>{b=>1},c=>[5,6]; has $.s is rw = [7,8]; method m(@x';
}

{
    @out = ();
    my class A { has @.l = 1,2,3; has %.h = a=>1,b=>2; has $.s is rw = 5; method m(@x) { @x }; method i($i) { @!l[$i] }; method two(@x, $y) { @x }; method n(:@x) { @x }; method sl(*@x) { @!l }; method none { @!l }; method r($k) is rw { %!h{$k} }; method hs { %!h } }; my $o = A.new; my @a = 1,2,3; my %h = a=>1,b=>2; my @i = 0,1; A.n(:x(@a))[1] = 7; out @a, $o.l;
    is @out.join('~'), '[1 7 3][1 2 3]', 'my class A { has @.l = 1,2,3; has %.h = a=>1,b=>2; has $.s is rw = 5; method m(@x) { @x }; method i(';
}

{
    @out = ();
    my class A { has @.l = 1,2,3; has %.h = a=>1,b=>2; has $.s is rw = 5; method m(@x) { @x }; method i($i) { @!l[$i] }; method two(@x, $y) { @x }; method n(:@x) { @x }; method sl(*@x) { @!l }; method none { @!l }; method r($k) is rw { %!h{$k} }; method hs { %!h } }; my $o = A.new; my @a = 1,2,3; my %h = a=>1,b=>2; my @i = 0,1; A.n(:x(@a))[0,1] = 7,8; out @a, $o.l;
    is @out.join('~'), '[7 8 3][1 2 3]', 'my class A { has @.l = 1,2,3; has %.h = a=>1,b=>2; has $.s is rw = 5; method m(@x) { @x }; method i(';
}
