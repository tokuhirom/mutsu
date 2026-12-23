use v6;
use Test;

# A slice or subscript of something that does not exist yet hands out containers;
# the first write creates the collections on the way (#23297).

plan 125;

{
    my %h=a=>{b=>1}; for %h{"a";*} { $_=9 };
    is (%h).gist, '{a => {b => 9}}', 'my %h=a=>{b=>1}; for %h{"a";*} { $_=9 }';
}

{
    my $s; $s<a b> X+= 2;
    is ($s).gist, '{a => 2, b => 2}', 'my $s; $s<a b> X+= 2';
}

{
    my $s; $s[1,2] X+= 2;
    is ($s).gist, '[(Any) 2 2]', 'my $s; $s[1,2] X+= 2';
}

{
    my $s; $s<a b> Z+= 2,3;
    is ($s).gist, '{a => 2, b => 3}', 'my $s; $s<a b> Z+= 2,3';
}

{
    my class A { has $.h is rw }; my $a=A.new; $a.h<a b> »=» 7;
    is ($a.h).gist, '{a => 7, b => 7}', 'class A { has $.h is rw }; my $a=A.new; $a.h<a b> »=» 7';
}

{
    my $s; for $s<a b> { $_ = 1 };
    is ($s).gist, '{a => 1, b => 1}', 'my $s; for $s<a b> { $_ = 1 }';
}

{
    my $s; sub f($x is rw) { $x = 1 }; f($s<a>);
    is ($s).gist, '{a => 1}', 'my $s; sub f($x is rw) { $x = 1 }; f($s<a>)';
}

{
    my %h; %h<x><a b> X+= 2;
    is (%h).gist, '{x => {a => 2, b => 2}}', 'my %h; %h<x><a b> X+= 2';
}

{
    my $s; for $s[0,1] { $_ = 1 };
    is ($s).gist, '[1 1]', 'my $s; for $s[0,1] { $_ = 1 }';
}

{
    my $s; for $s<a> { $_ = 1 };
    is ($s).gist, '{a => 1}', 'my $s; for $s<a> { $_ = 1 }';
}

{
    my $s; for $s<x><a b> { $_ = 1 };
    is ($s).gist, '{x => {a => 1, b => 1}}', 'my $s; for $s<x><a b> { $_ = 1 }';
}

{
    my @a; for @a[2]<a b> { $_ = 1 };
    is (@a).gist, '[(Any) (Any) {a => 1, b => 1}]', 'my @a; for @a[2]<a b> { $_ = 1 }';
}

{
    my $s; $s<a b> = 1, 2;
    is ($s).gist, '{a => 1, b => 2}', 'my $s; $s<a b> = 1, 2';
}

{
    my $s; ($s<a>, $s<b>) X+= 2;
    is ($s).gist, '{a => 2, b => 2}', 'my $s; ($s<a>, $s<b>) X+= 2';
}

{
    my $s; for $s[0..1] { $_ = 1 };
    is ($s).gist, '[1 1]', 'my $s; for $s[0..1] { $_ = 1 }';
}

{
    my $s; for $s[^2] { $_ = 1 };
    is ($s).gist, '[1 1]', 'my $s; for $s[^2] { $_ = 1 }';
}

{
    my $s; for $s{"a".."b"} { $_ = 1 };
    is ($s).gist, '{a => 1, b => 1}', 'my $s; for $s{"a".."b"} { $_ = 1 }';
}

{
    my $s; for $s[0]<a b> { $_ = 1 };
    is ($s).gist, '[{a => 1, b => 1}]', 'my $s; for $s[0]<a b> { $_ = 1 }';
}

{
    my $s; for $s<a>[0,1] { $_ = 1 };
    is ($s).gist, '{a => [1 1]}', 'my $s; for $s<a>[0,1] { $_ = 1 }';
}

{
    my %h; for %h<x>[0,1] { $_ = 1 };
    is (%h).gist, '{x => [1 1]}', 'my %h; for %h<x>[0,1] { $_ = 1 }';
}

{
    my @a; for @a[0][0,1] { $_ = 1 };
    is (@a).gist, '[[1 1]]', 'my @a; for @a[0][0,1] { $_ = 1 }';
}

{
    my $s; $s<a b>.map({ $_ = 1 });
    is ($s).gist, '{a => 1, b => 1}', 'my $s; $s<a b>.map({ $_ = 1 })';
}

{
    my $s; my $x := $s<a b>; $x[0] = 5;
    is ($s).gist, '{a => 5}', 'my $s; my $x := $s<a b>; $x[0] = 5';
}

{
    my $s; sub f(\p) { p[0] = 1 }; f($s<a b>);
    is ($s).gist, '{a => 1}', 'my $s; sub f(\\p) { p[0] = 1 }; f($s<a b>)';
}

{
    my $s; sub f(\p) { p = 1 }; f($s<a>);
    is ($s).gist, '{a => 1}', 'my $s; sub f(\\p) { p = 1 }; f($s<a>)';
}

{
    my $s; sub f(\p) { 1 }; f($s<a b>);
    is ($s).gist, '(Any)', 'my $s; sub f(\\p) { 1 }; f($s<a b>)';
}

{
    my $s; sub f($p is raw) { $p = 1 }; f($s[2]);
    is ($s).gist, '[(Any) (Any) 1]', 'my $s; sub f($p is raw) { $p = 1 }; f($s[2])';
}

{
    my $s; sub f($p is rw) { $p = 1 }; f($s<a><b>);
    is ($s).gist, '{a => {b => 1}}', 'my $s; sub f($p is rw) { $p = 1 }; f($s<a><b>)';
}

{
    my $s; sub f($p is rw) { 1 }; f($s<a>);
    is ($s).gist, '(Any)', 'my $s; sub f($p is rw) { 1 }; f($s<a>)';
}

{
    my %h; sub f($p is rw) { 1 }; f(%h<a>);
    is (%h).gist, '{}', 'my %h; sub f($p is rw) { 1 }; f(%h<a>)';
}

{
    my %h; sub f($p is rw) { $p++ }; f(%h<a>); f(%h<a>);
    is (%h).gist, '{a => 2}', 'my %h; sub f($p is rw) { $p++ }; f(%h<a>); f(%h<a>)';
}

{
    my class A { has $.h is rw; method m { $_ = 1 for $!h<a b>; self } };
    is (A.new.m.h).gist, '{a => 1, b => 1}', 'class A { has $.h is rw; method m { $_ = 1 for $!h<a b>; self } }';
}

{
    my class A { has $.h is rw }; my $a=A.new; for $a.h<a b> { $_ = 1 };
    is ($a.h).gist, '{a => 1, b => 1}', 'class A { has $.h is rw }; my $a=A.new; for $a.h<a b> { $_ = 1 }';
}

{
    my class A { has $.h is rw }; my $a=A.new; my $x := $a.h<a>; $x = 1;
    is ($a.h).gist, '{a => 1}', 'class A { has $.h is rw }; my $a=A.new; my $x := $a.h<a>; $x = 1';
}

{
    my class A { has $.h is rw }; my $a=A.new; $a.h<a b> X+= 7;
    is ($a.h).gist, '{a => 7, b => 7}', 'class A { has $.h is rw }; my $a=A.new; $a.h<a b> X+= 7';
}

{
    my class A { has $.h is rw }; my $a=A.new; $a.h<a b> = 7, 8;
    is ($a.h).gist, '{a => 7, b => 8}', 'class A { has $.h is rw }; my $a=A.new; $a.h<a b> = 7, 8';
}

{
    my class A { has $.h is rw }; my $a=A.new; $a.h[0,1] Z= 7, 8;
    is ($a.h).gist, '[7 8]', 'class A { has $.h is rw }; my $a=A.new; $a.h[0,1] Z= 7, 8';
}

{
    my $s; ($s<a b>, my $t) »=» 3;
    is ($s).gist, '{a => 3, b => 3}', 'my $s; ($s<a b>, my $t) »=» 3';
}

{
    my $s; $s<a b> »=» 3;
    is ($s).gist, '{a => 3, b => 3}', 'my $s; $s<a b> »=» 3';
}

{
    my $s; $s<a b> Z= 3, 4;
    is ($s).gist, '{a => 3, b => 4}', 'my $s; $s<a b> Z= 3, 4';
}

{
    my $s; $s<a b> X~= "x";
    is ($s).gist, '{a => x, b => x}', 'my $s; $s<a b> X~= "x"';
}

{
    my $s; $s<a b> »//=» 3;
    is ($s).gist, '{a => 3, b => 3}', 'my $s; $s<a b> »//=» 3';
}

{
    my $s; $s<a a> X+= 2;
    is ($s).gist, '{a => 2}', 'my $s; $s<a a> X+= 2';
}

{
    my $s; for $s<a>, $s<b> { $_ = 1 };
    is ($s).gist, '{a => 1, b => 1}', 'my $s; for $s<a>, $s<b> { $_ = 1 }';
}

{
    my $s; $_++ for $s<a b>;
    is ($s).gist, '{a => 1, b => 1}', 'my $s; $_++ for $s<a b>';
}

{
    my $s; $_++ for $s<a>;
    is ($s).gist, '{a => 1}', 'my $s; $_++ for $s<a>';
}

{
    my $s; .push(1) for $s<a b>;
    is ($s).gist, '{a => [1], b => [1]}', 'my $s; .push(1) for $s<a b>';
}

{
    my $s; $s<a b>».push(1);
    is ($s).gist, '{a => [1], b => [1]}', 'my $s; $s<a b>».push(1)';
}

{
    my $x=1; sub f(|c) { c[0]=9 }; f($x);
    is ($x).gist, '9', 'my $x=1; sub f(|c) { c[0]=9 }; f($x)';
}

{
    my @x=1,2; sub f(|c) { c[0]=9 }; f(@x[0]);
    is (@x).gist, '[9 2]', 'my @x=1,2; sub f(|c) { c[0]=9 }; f(@x[0])';
}

{
    my $x=1; sub f(|c) { c<a>=9 }; f(a => $x);
    is ($x).gist, '9', 'my $x=1; sub f(|c) { c<a>=9 }; f(a => $x)';
}

{
    my @a=[1,2],[3,4]; my \x=@a[0;0]; x=9;
    is (@a).gist, '[[9 2] [3 4]]', 'my @a=[1,2],[3,4]; my \\x=@a[0;0]; x=9';
}

{
    my @a=[1,2],[3,4]; @a[0;0].&{$_=9};
    is (@a).gist, '[[9 2] [3 4]]', 'my @a=[1,2],[3,4]; @a[0;0].&{$_=9}';
}

{
    my @a=[1,2],[3,4]; @a[0][0].&{$_=9};
    is (@a).gist, '[[9 2] [3 4]]', 'my @a=[1,2],[3,4]; @a[0][0].&{$_=9}';
}

{
    my %h=a=>{b=>1}; for %h{"a";"b"} { $_=9 };
    is (%h).gist, '{a => {b => 9}}', 'my %h=a=>{b=>1}; for %h{"a";"b"} { $_=9 }';
}

{
    my %h=a=>{b=>1}; for %h{*;"b"} { $_=9 };
    is (%h).gist, '{a => {b => 9}}', 'my %h=a=>{b=>1}; for %h{*;"b"} { $_=9 }';
}

{
    my @a=[1,2],[3,4]; for @a[0;*] { $_=9 };
    is (@a).gist, '[[9 9] [3 4]]', 'my @a=[1,2],[3,4]; for @a[0;*] { $_=9 }';
}

{
    my @a=[1,2],[3,4]; for @a[*;0] { $_=9 };
    is (@a).gist, '[[9 2] [9 4]]', 'my @a=[1,2],[3,4]; for @a[*;0] { $_=9 }';
}

{
    my %b=a=>1; my $x := %b.AT-KEY("a"); $x=9;
    is (%b).gist, '{a => 9}', 'my %b=a=>1; my $x := %b.AT-KEY("a"); $x=9';
}

{
    my @b=1,2; my $x := @b.AT-POS(0); $x=9;
    is (@b).gist, '[9 2]', 'my @b=1,2; my $x := @b.AT-POS(0); $x=9';
}

{
    my $s; .push(1) for $s<a>;
    is ($s).gist, '{a => [1]}', 'my $s; .push(1) for $s<a>';
}

{
    my %h; .push(1) for %h<a b>;
    is (%h).gist, '{a => [1], b => [1]}', 'my %h; .push(1) for %h<a b>';
}

{
    my $s; for $s<a b> { .push(1) };
    is ($s).gist, '{a => [1], b => [1]}', 'my $s; for $s<a b> { .push(1) }';
}

{
    my $s; for $s<a b> { $_[0]=1 };
    is ($s).gist, '{a => [1], b => [1]}', 'my $s; for $s<a b> { $_[0]=1 }';
}

{
    my $s; for $s<a b> { $_[0]++ };
    is ($s).gist, '{a => [1], b => [1]}', 'my $s; for $s<a b> { $_[0]++ }';
}

{
    my $s; for $s<a b> { $_<x> = 1 };
    is ($s).gist, '{a => {x => 1}, b => {x => 1}}', 'my $s; for $s<a b> { $_<x> = 1 }';
}

{
    my $s; for $s<a b> -> $x is rw { $x[0]=1 };
    is ($s).gist, '{a => [1], b => [1]}', 'my $s; for $s<a b> -> $x is rw { $x[0]=1 }';
}

{
    my $s; for $s<a b> -> $x is rw { $x++ };
    is ($s).gist, '{a => 1, b => 1}', 'my $s; for $s<a b> -> $x is rw { $x++ }';
}

{
    my $s; for $s<a b> -> $x is rw { $x ~= "a" };
    is ($s).gist, '{a => a, b => a}', 'my $s; for $s<a b> -> $x is rw { $x ~= "a" }';
}

{
    my $s; for $s<a b> <-> $x { $x = 1 };
    is ($s).gist, '{a => 1, b => 1}', 'my $s; for $s<a b> <-> $x { $x = 1 }';
}

{
    my $s; for $s<a b> -> \x { x = 1 };
    is ($s).gist, '{a => 1, b => 1}', 'my $s; for $s<a b> -> \\x { x = 1 }';
}

{
    my $s; for $s<a b> <-> $x, $y { $x = 1; $y = 2 };
    is ($s).gist, '{a => 1, b => 2}', 'my $s; for $s<a b> <-> $x, $y { $x = 1; $y = 2 }';
}

{
    my $s; for $s<a b> -> \x, \y { x = 1; y = 2 };
    is ($s).gist, '{a => 1, b => 2}', 'my $s; for $s<a b> -> \\x, \\y { x = 1; y = 2 }';
}

{
    my $s; for $s<a b> { my $r := $_; $r = 1 };
    is ($s).gist, '{a => 1, b => 1}', 'my $s; for $s<a b> { my $r := $_; $r = 1 }';
}

{
    my $s; for $s<a b> { my $r = $_; $r = 1 };
    is ($s).gist, '(Any)', 'my $s; for $s<a b> { my $r = $_; $r = 1 }';
}

{
    my $s; for $s<a b> { my $c = { $_ = 1 }; $c() };
    is ($s).gist, '{a => 1, b => 1}', 'my $s; for $s<a b> { my $c = { $_ = 1 }; $c() }';
}

{
    my $s; for $s<a b> { sub f($p is rw) { $p = 1 }; f($_) };
    is ($s).gist, '{a => 1, b => 1}', 'my $s; for $s<a b> { sub f($p is rw) { $p = 1 }; f($_) }';
}

{
    my $s; for $s<a b> { sub f($p is rw) { $p++ }; f($_) };
    is ($s).gist, '{a => 1, b => 1}', 'my $s; for $s<a b> { sub f($p is rw) { $p++ }; f($_) }';
}

{
    my $s; for $s<a b> { $_ //= 3 };
    is ($s).gist, '{a => 3, b => 3}', 'my $s; for $s<a b> { $_ //= 3 }';
}

{
    my $s; for $s<a b> { $_ = [1]; .push(2) };
    is ($s).gist, '{a => [1 2], b => [1 2]}', 'my $s; for $s<a b> { $_ = [1]; .push(2) }';
}

{
    my %h; for %h<x>, %h<y> { $_ = 1 };
    is (%h).gist, '{x => 1, y => 1}', 'my %h; for %h<x>, %h<y> { $_ = 1 }';
}

{
    my @a; for @a[2] { $_ = 5 };
    is (@a).gist, '[(Any) (Any) 5]', 'my @a; for @a[2] { $_ = 5 }';
}

{
    my @a; for @a[0,1] { .push(3) };
    is (@a).gist, '[[3] [3]]', 'my @a; for @a[0,1] { .push(3) }';
}

{
    my @a; for @a[0,1] { $_<k> = 3 };
    is (@a).gist, '[{k => 3} {k => 3}]', 'my @a; for @a[0,1] { $_<k> = 3 }';
}

{
    my $s; for $s<a b> { for $_<c d> { $_ = 1 } };
    is ($s).gist, '{a => {c => 1, d => 1}, b => {c => 1, d => 1}}', 'my $s; for $s<a b> { for $_<c d> { $_ = 1 } }';
}

{
    my $s; for $s<a b> { given $_ { $_ = 1 } };
    is ($s).gist, '{a => 1, b => 1}', 'my $s; for $s<a b> { given $_ { $_ = 1 } }';
}

{
    my $s; my @r = do for $s<a b> { $_ }; @r[0] = 1;
    is ($s).gist, '(Any)', 'my $s; my @r = do for $s<a b> { $_ }; @r[0] = 1';
}

{
    my $s; given $s<a> { $_[0]=1 };
    is ($s).gist, '{a => [1]}', 'my $s; given $s<a> { $_[0]=1 }';
}

{
    my $s; given $s<a> { $_<x>++ };
    is ($s).gist, '{a => {x => 1}}', 'my $s; given $s<a> { $_<x>++ }';
}

{
    my $s; with $s<a> { } else { $_ = 1 };
    is ($s).gist, '{a => 1}', 'my $s; with $s<a> { } else { $_ = 1 }';
}

{
    my %h; %h<a b>».push(1);
    is (%h).gist, '{a => [1], b => [1]}', 'my %h; %h<a b>».push(1)';
}

{
    my $s; $s<a b>».push(1); $s<a b>».push(2);
    is ($s).gist, '{a => [1 2], b => [1 2]}', 'my $s; $s<a b>».push(1); $s<a b>».push(2)';
}

{
    my $s; $s[0,1]».push(1);
    is ($s).gist, '[[1] [1]]', 'my $s; $s[0,1]».push(1)';
}

{
    my %h=:1a,:2b; %h{*}.map({$_=9});
    is (%h).gist, '{a => 9, b => 9}', 'my %h=:1a,:2b; %h{*}.map({$_=9})';
}

{
    my %h=:1a; my @k=<a b>; %h{@k}.map({$_=9});
    is (%h).gist, '{a => 9, b => 9}', 'my %h=:1a; my @k=<a b>; %h{@k}.map({$_=9})';
}

{
    my %h; %h<a b>.map({$_=1});
    is (%h).gist, '{a => 1, b => 1}', 'my %h; %h<a b>.map({$_=1})';
}

{
    my $s; $s<a b>.map({ .push(1) });
    is ($s).gist, '{a => [1], b => [1]}', 'my $s; $s<a b>.map({ .push(1) })';
}

{
    my %h=:1a,:2b;
    is (%h<a b>.grep(* > 1)).gist, '(2)', 'my %h=:1a,:2b';
}

{
    my %h=:1a,:2b; .++ for %h<a b>.grep(* > 1);
    is (%h).gist, '{a => 1, b => 3}', 'my %h=:1a,:2b; .++ for %h<a b>.grep(* > 1)';
}

{
    my %h=:1a,:2b;
    is (%h<a b>.kv).gist, '(0 1 1 2)', 'my %h=:1a,:2b';
}

{
    my %h=:1a,:2b;
    is (%h<a b>.pairs.sort).gist, '(0 => 1 1 => 2)', 'my %h=:1a,:2b';
}

{
    my %h=:1a,:2b;
    is (%h<a c>.values).gist, '(1 (Any))', 'my %h=:1a,:2b';
}

{
    my %h=:1a,:2b;
    is (%h{*}.values.sort).gist, '(1 2)', 'my %h=:1a,:2b';
}

{
    my %h=:1a,:2b; my @x = %h<a b>.map({$_}); @x[0]=5;
    is (%h).gist, '{a => 1, b => 2}', 'my %h=:1a,:2b; my @x = %h<a b>.map({$_}); @x[0]=5';
}

{
    my $h={:1a,:2b}; $h<a b>.map({$_++});
    is ($h<a>).gist, '2', 'my $h={:1a,:2b}; $h<a b>.map({$_++})';
}

{
    my $h={a=>{:1x},b=>{:2x}};
    is ($h<a b>.map(*<x>)).gist, '(1 2)', 'my $h={a=>{:1x},b=>{:2x}}';
}

{
    my $h={a=>{:1x},b=>{:2x}};
    is ($h<a><x y>.map({$_ // 0})).gist, '(1 0)', 'my $h={a=>{:1x},b=>{:2x}}';
}

{
    my $l=(1,2,3);
    is ($l[0,1].map(*+1)).gist, '(2 3)', 'my $l=(1,2,3)';
}

{
    my $l=(1,2,3);
    is ($l[0..5].map({$_ // 0})).gist, '(1 2 3 0 0 0)', 'my $l=(1,2,3)';
}

{
    my $r=1..5;
    is ($r[1,2].map(*+1)).gist, '(3 4)', 'my $r=1..5';
}

{
    my $s="abc";
    is ($s[0,1].map({$_ // 0})).gist, '(abc 0)', 'my $s="abc"';
}

{
    my $m="abc" ~~ /(.)(.)/;
    is ($m[0,1].map(~*)).gist, '(a b)', 'my $m="abc" ~~ /(.)(.)/';
}

{
    my $m="abc" ~~ /$<x>=(.)$<y>=(.)/;
    is ($m<x y>.map(~*)).gist, '(a b)', 'my $m="abc" ~~ /$<x>=(.)$<y>=(.)/';
}

{
    my %h=:1a; %h<a b> X~= "x";
    is (%h).gist, '{a => 1x, b => x}', 'my %h=:1a; %h<a b> X~= "x"';
}

{
    my @a=Any,Any; @a X~= "x";
    is (@a).gist, '[x x]', 'my @a=Any,Any; @a X~= "x"';
}

{
    my @a=Any,Any; @a X-= 2;
    is (@a).gist, '[-2 -2]', 'my @a=Any,Any; @a X-= 2';
}

{
    my @a=Any,Any; @a X*= 2;
    is (@a).gist, '[2 2]', 'my @a=Any,Any; @a X*= 2';
}

{
    my @a=Any,Any; @a X&&= 2;
    is (@a).gist, '[2 2]', 'my @a=Any,Any; @a X&&= 2';
}

{
    my @a=Any,Any; @a Xmax= 2;
    is (@a).gist, '[2 2]', 'my @a=Any,Any; @a Xmax= 2';
}

{
    my @a=Any,Any; @a Xmin= 2;
    is (@a).gist, '[2 2]', 'my @a=Any,Any; @a Xmin= 2';
}

{
    my @a=Any,Any; @a X//= 2;
    is (@a).gist, '[2 2]', 'my @a=Any,Any; @a X//= 2';
}

{
    my @a=Any,1; @a Z+= 2,3;
    is (@a).gist, '[2 4]', 'my @a=Any,1; @a Z+= 2,3';
}

{
    my @a=Any,1; @a Z~= 2,3;
    is (@a).gist, '[2 13]', 'my @a=Any,1; @a Z~= 2,3';
}

{
    my class A { has %.h }; my $a=A.new(h=>{:1a}); $a.h<a b>.map({$_=3});
    is ($a.h).gist, '{a => 3, b => 3}', 'class A { has %.h }; my $a=A.new(h=>{:1a}); $a.h<a b>.map({$_=3})';
}

{
    my @a=[1,2],[3]; @a[0][0,1].map({$_=7});
    is (@a).gist, '[[7 7] [3]]', 'my @a=[1,2],[3]; @a[0][0,1].map({$_=7})';
}

# vim: expandtab shiftwidth=4
