use v6;
use Test;

# Each snippet is one rakudo accepts and mutsu's parser once refused
# (#23182). `.AST` parses it without running it.
my @snippets = Q:to/SNIPPETS/.split("\n---\n");
unit sub MAIN() { }
---
unit sub f($a) { 1 }
---
unit proto sub f(|) {*}
---
my @a; @a.race:8degree;
---
my @a; @a.race:8degree:200batch;
---
my @a; @a.race:8degree.grep(1);
---
my ($a, $b) Z= 1, 2;
---
my ($a, $b) X= 0;
---
my ($a, $b).say;
---
my ($a, $b)».say;
---
my Int ($a, $b)».=new;
---
my ($a, $b); ($a, $b)».=new;
---
my ($a, $b); ($a, $b)>>.=abs;
---
my @a; my &f; @a».=&f;
---
my @a; my &f; @a>>.=&f(2);
---
class C { has (Int $!a); }
---
class C2 { has (&!a, &!b); }
---
class C3 { has (Int $.a, Str $.b); }
---
class C4 { has ($.a is default(2)); }
---
class C5 { has Callable &.e; }
---
class C6 { has Int &!e; }
---
class C7 { has Int &.e = { 1 }; }
---
class C8 { has $.t handles top => 'tail'; }
---
class C9 { has $.t handles (|<push pop>, top => <tail>); }
---
class C10 { has $.t handles count => <elems>; }
---
while my @f < 8 { last }
---
until my $d < 1 { last }
---
given my %h { }
---
repeat { 1 } until my $d < 1;
---
dist [1, 2]; sub dist($x) { }
---
foo <a b>; sub foo($x) { }
---
foo /a/; sub foo($x) { }
---
foo *; sub foo($x) { }
---
foo -> { }; sub foo($x) { }
---
foo sub { 1 }; sub foo($x) { }
---
foo do { 1 }; sub foo($x) { }
---
foo not 1; sub foo($x) { }
---
foo try 1; sub foo($x) { }
---
foo ∞; sub foo($x) { }
---
foo \1; sub foo($x) { }
---
foo ...; sub foo($x) { }
---
foo class { }, 1; sub foo(|) { }
---
.say for foo [1], [2]; sub foo(|) { }
---
sub ff(|) { }; f ff; sub f($t) { }
---
printf <%d>, 1;
---
sprintf <a>;
---
comb /./, "a";
---
minmax [1, 2];
---
kv [1];
---
uc <a>;
---
uc not 1;
---
uc *;
---
uc do { 1 };
---
mkdir <a>;
---
1 and die if 1;
---
say 1 || die unless 1;
---
(die if 1);
---
[die];
---
(say 1; exit if 1) if 1;
---
(1; 2 if 1);
---
(say $_ for 1, 2; say '');
---
(1 with 2; 3);
---
(1; 1...5);
---
loop (my $t := 1; $t < 1; $t := 2) { }
---
loop (state $x++; 0; 1) { }
---
class C11 { also is Hash[Int, Str]; }
---
class C12 { also is Array[Int:D]; }
---
class C13 { has $.x is default(1, 2); }
---
sub f(\m where m == 0) { }
---
sub f(\q where { q == 0 }) { }
---
sub f($x where { 1 } | { 2 }) { }
---
sub f(Int $y where { $y > 4 } && $y > 1900) { }
---
sub f($x where { 1 }.so) { }
---
sub f([$a, $b] where { True }) { }
---
sub f(|x ($y, :$z) where 1) { }
---
sub f($x where { * }) { }
---
sub f([$y, $z] = [1, 2]) { }
---
multi e(:m((0,0))) { }
---
given 1 -> $x --> Int { 1 }
---
-> ::T | { }
---
for <-> $x { $x } { 1 }
---
my $c; .&$c;
---
my $c; .&$c();
---
my &o; .&(&o o &o);
---
.&(* + 1);
---
-:16<ff>;
---
-:16("ff");
---
-:2<101>;
---
my $a; -^$a;
---
my $a; ---$a;
---
|1..2;
---
~∞;
---
my $a; ^not $a;
---
my @a; @a X∪= 1;
---
my @a; @a Z(|)= 1;
---
my %h; %h.values X(-)= 1;
---
my $a; $a R(+)= 1;
---
1 S(+) 2;
---
1 R!(<) 2;
---
1 !R== 2;
---
1 R!== 2;
---
my @a; my @b; @a X!(<) @b;
---
my @a; my @b; @a RX== @b;
---
[!(<)] 1, 2;
---
my $a; $a ...= 1;
---
my ($a, $b); ($a, $b) %%= 1;
---
my ($a, $b); ($a, $b) mod= 1;
---
my ($a, $b); ($a, $b) minmax= 1;
---
my $c; say $c ⚛+= 1;
---
my $c; ($c := 1) = 2;
---
my @a; my $c; @a »=» $c = 3;
---
my @x; @x «+»= 1;
---
my @x; @x »-«= @x;
---
my @x; @x <<*>>= 1;
---
my @a; for ^«@a { }
---
1× 2;
---
1≤ 2;
---
1∈ 2;
---
constant td1 = 2; 5%td1;
---
my \j = 1; my \c = 2; j%c;
---
1....chars;
---
say ㉜X+㉎;
---
BEGIN { 1 } == 1;
---
INIT { 1 } // 2;
---
react { done } // 1;
---
CHECK { 1 } => 1;
---
END { 1 } ?? 1 !! 2;
---
DOC INIT { 1 } if 1;
---
{ $_ } ?? 1 !! 2;
---
{ $_ } Z 1;
---
{ 1 }».abs;
---
{ 1 }[0]:exists;
---
({ 1 }
.b);
---
qx/a/ + 1;
---
LEAVE .close with 1 if 1;
---
my $a; $a.abs: if 1;
---
my $a; .abs: for $a;
---
1 ?? 2 !! 1...5;
---
my @a; my @b; 1 ?? 2 !! @a X @b;
---
1 ?? Int:D !! 2;
---
my $a; $a.=abs ?? 1 !! 2;
---
.=abs ?? 1 !! 2;
---
my $a; $a .= abs + 1;
---
[my $x := 1,];
---
my @a; [@a[0] = 1,];
---
[try 1,];
---
[do 1 if 1,];
---
sub f(|) { }; f(1...5,);
---
sub f(|) { }; my $a; f $a := 1;
---
sub p(|) { }; say {a => 1, p};
---
class C14 { }; [C14::];
---
Foo::bar { 1 };
---
my $x = Foo::bar { 1 };
---
Foo::Bar:ver<1>;
---
my $d; temp $d.a.b = True;
---
my $d; let $d.a.b = 1;
---
my $x = role :: does Callable { };
---
$_.:['+'];
---
[1, [[+] 1, 2]];
---
[1, [*]];
---
sub term:<|AB|> { 1 }; |AB|;
---
½i;
---
"$()";
---
"a$()b";
---
"$[1]";
---
"$=pod";
---
"$~MAIN";
---
"\³";
---
"\½";
---
my @l; "@l.raku.trans('"' => '\'')";
---
my $a; "{$a.=n ?? 'on' !! 'off'}";
---
qq|{$_||''}|;
---
qq/{1/2}/;
---
qq!{!1}!;
---
qq,{(1,2)},;
---
my $a; qq/$a.b(/a/)/;
---
qq/$//;
---
qx/\//;
---
qqx/\//;
---
s /a/b/;
---
tr /a/b/;
---
S /a/b/;
---
s {a} = 1;
---
qx /a/;
---
qx [a];
---
m -a-;
---
q\a\;
---
«\"»;
---
«a \# b»;
---
qq:to/END/;
a
END 
---
q:to<<E>>;
a
E
---
q:to[[E]];
a
E
---
$_ ~~ /a/ + 1;
---
my $s; 1 && $s = 2 orelse 3 && $s = 4;
---
my $s; my %c; $s = %c<a> // %c<b> = 2;
---
my $x; ($x := Array.new: 1) = 1;
---
infix:«%»(1, 2);
---
infix:«&»(1, 2);
---
class Q { sub postfix:<j>($x) is export { } }; import Q; say 4j;
---
class Q2 { sub ff($x) is export { } }; import Q2; say ff 4;
---
sub postfix:<++z>($a) { }; my $a; $a++z;
---
sub postfix:<--z>($a) { }; my $a; $a--z;
---
sub postfix:«->t»($a) { }; my $a; $a->t;
---
sub infix:< foo >($a, $b) { }; 1 foo 2;
SNIPPETS

plan @snippets.elems;

for @snippets -> $snippet {
    my $source = $snippet.chomp;
    lives-ok { $source.AST }, $source.subst("\n", '␤', :g);
}
