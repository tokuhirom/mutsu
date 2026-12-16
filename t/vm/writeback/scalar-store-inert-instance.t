use Test;
class P { has $.x; method m() { self } }
class A is Array { }
my $o = P.new(x => 1);
my $t;
my $i = 0;
my $a = A.new(1, 2);
my $s;
while $i < 300 { $t = $o.m(); $s = $a; $i++ }
ok $t === $o, 'a plain object stored in a loop keeps its identity';
is $t.x, 1, 'and its attributes';
my $n = 0;
$n++ for $s;
is $n, 1, 'an Array subclass stored in a $ variable stays one item';
is $s.raku, $a.raku, 'and renders as the itemized source';
class H is Hash { }
my $hh = H.new; my $u;
$i = 0;
while $i < 300 { $u = $hh; $i++ }
$n = 0; $n++ for $u;
is $n, 1, 'a Hash subclass stored in a loop stays one item';
done-testing;
