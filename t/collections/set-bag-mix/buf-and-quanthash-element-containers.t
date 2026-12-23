use v6;
use Test;

# The elements of a Buf and the weights of a QuantHash are written through
# `for`, `:=`, `is rw` parameters and assignment metaoperators (#23277, #23297).

plan 54;

{
    my $b=buf8.new(5,2);
    is ($b[*]).gist, '(5 2)', 'my $b=buf8.new(5,2)';
}

{
    my $b=buf8.new(1,2); for $b.list { $_=9 };
    is ($b).gist, 'Buf[uint8]:0x<09 09>', 'my $b=buf8.new(1,2); for $b.list { $_=9 }';
}

{
    my $b=buf8.new(1,2); for @$b { $_=9 };
    is ($b).gist, 'Buf[uint8]:0x<09 09>', 'my $b=buf8.new(1,2); for @$b { $_=9 }';
}

{
    my $b=buf8.new(1,2); for $b[] { $_=9 };
    is ($b).gist, 'Buf[uint8]:0x<09 09>', 'my $b=buf8.new(1,2); for $b[] { $_=9 }';
}

{
    my $b=buf8.new(1,2); $b[0,1].map({ $_=9 });
    is ($b).gist, 'Buf[uint8]:0x<09 09>', 'my $b=buf8.new(1,2); $b[0,1].map({ $_=9 })';
}

{
    my $b=<a a>.BagHash; my $x := $b.AT-KEY("a"); $x=9;
    is ($b).gist, 'BagHash(a(9))', 'my $b=<a a>.BagHash; my $x := $b.AT-KEY("a"); $x=9';
}

{
    my $s = <a b>.BagHash; $s<a c> X+= 2;
    is ($s.sort).gist, '(a => 3 b => 1 c => 2)', 'my $s = <a b>.BagHash; $s<a c> X+= 2';
}

{
    my %s := <a b>.SetHash; %s<a c> X= False;
    is (%s.keys.sort).gist, '(b)', 'my %s := <a b>.SetHash; %s<a c> X= False';
}

{
    my $bag=<a a b>.BagHash; $_++ for $bag<a c>;
    is ($bag.sort).gist, '(a => 3 b => 1 c => 1)', 'my $bag=<a a b>.BagHash; $_++ for $bag<a c>';
}

{
    my $bag=<a a b>.BagHash; my $x := $bag<a>; $x = 5;
    is ($bag.sort).gist, '(a => 5 b => 1)', 'my $bag=<a a b>.BagHash; my $x := $bag<a>; $x = 5';
}

{
    my $b=<a b>.BagHash; $b<a c> X*= 3;
    is ($b.sort).gist, '(a => 3 b => 1)', 'my $b=<a b>.BagHash; $b<a c> X*= 3';
}

{
    my $b=<a b>.BagHash; $b<a c> Z+= 3,4;
    is ($b.sort).gist, '(a => 4 b => 1 c => 4)', 'my $b=<a b>.BagHash; $b<a c> Z+= 3,4';
}

{
    my $b=<a b>.BagHash; $b<a c> »+=» 3;
    is ($b.sort).gist, '(a => 4 b => 1 c => 3)', 'my $b=<a b>.BagHash; $b<a c> »+=» 3';
}

{
    my $b=<a b>.BagHash;
    is (($b<a c> X+ 3)).gist, '(4 3)', 'my $b=<a b>.BagHash';
}

{
    my $b=<a b>.MixHash; $b<a c> X+= 1.5;
    is ($b.sort).gist, '(a => 2.5 b => 1 c => 1.5)', 'my $b=<a b>.MixHash; $b<a c> X+= 1.5';
}

{
    my $b=<a b>.BagHash;
    is ([+] $b<a b>).gist, '2', 'my $b=<a b>.BagHash';
}

{
    my $x = 3; my $p := Proxy.new(FETCH => { $x }, STORE => -> $, $v { $x = $v }); ($p,) X+= 2;
    is ($x).gist, '5', 'my $x = 3; my $p := Proxy.new(FETCH => { $x }, STORE => -> $, $v { $x = $v }); ($p,) X+= 2';
}

{
    my $x = 3; my $p := Proxy.new(FETCH => { $x }, STORE => -> $, $v { $x = $v });
    is ((($p, $p) X+ 2)).gist, '(5 5)', 'my $x = 3; my $p := Proxy.new(FETCH => { $x }, STORE => -> $, $v { $x = $v })';
}

{
    my $b=buf8.new(5,2);
    is ($b[*-1]).gist, '2', 'my $b=buf8.new(5,2)';
}

{
    my $b=blob8.new(5,2);
    is ($b[*]).gist, '(5 2)', 'my $b=blob8.new(5,2)';
}

{
    my $b=buf8.new(5,2);
    is ($b[*].WHAT).gist, '(List)', 'my $b=buf8.new(5,2)';
}

{
    my $b=buf8.new(5,2);
    is ($b[]).gist, 'Buf[uint8]:0x<05 02>', 'my $b=buf8.new(5,2)';
}

{
    my $b=buf8.new(5,2); $b[*] = 7,8;
    is ($b).gist, 'Buf[uint8]:0x<07 08>', 'my $b=buf8.new(5,2); $b[*] = 7,8';
}

{
    my $b=buf8.new(5,2); $_++ for $b[*];
    is ($b).gist, 'Buf[uint8]:0x<06 03>', 'my $b=buf8.new(5,2); $_++ for $b[*]';
}

{
    my $b=buf8.new(5,2); $b[0]=True;
    is ($b).gist, 'Buf[uint8]:0x<01 02>', 'my $b=buf8.new(5,2); $b[0]=True';
}

{
    my $b=buf8.new(5,2); $b[0]=300;
    is ($b).gist, 'Buf[uint8]:0x<2C 02>', 'my $b=buf8.new(5,2); $b[0]=300';
}

{
    my $b=buf8.new(5,2); $b[0]=-1;
    is ($b).gist, 'Buf[uint8]:0x<FF 02>', 'my $b=buf8.new(5,2); $b[0]=-1';
}

{
    my $b=buf8.new(5,2); $b[0]=Order::More;
    is ($b).gist, 'Buf[uint8]:0x<01 02>', 'my $b=buf8.new(5,2); $b[0]=Order::More';
}

{
    my $b=buf8.new(5,2); for $b.values { $_=9 };
    is ($b).gist, 'Buf[uint8]:0x<09 09>', 'my $b=buf8.new(5,2); for $b.values { $_=9 }';
}

{
    my $b=buf8.new(5,2); my @a = $b.list; @a[0] = 9;
    is ($b).gist, 'Buf[uint8]:0x<05 02>', 'my $b=buf8.new(5,2); my @a = $b.list; @a[0] = 9';
}

{
    my $b=buf8.new(5,2); $_++ for $b.list;
    is ($b).gist, 'Buf[uint8]:0x<06 03>', 'my $b=buf8.new(5,2); $_++ for $b.list';
}

{
    my $b=Buf[int64].new(5,2); $b[0]=-2**63;
    is ($b[0]).gist, '-9223372036854775808', 'my $b=Buf[int64].new(5,2); $b[0]=-2**63';
}

{
    my $b=buf64.new(5,2); $b[0]=2**64-1;
    is ($b[0]).gist, '18446744073709551615', 'my $b=buf64.new(5,2); $b[0]=2**64-1';
}

{
    my $b=buf8.new(5,2); $b[0]=2**64-1;
    is ($b[0]).gist, '255', 'my $b=buf8.new(5,2); $b[0]=2**64-1';
}

{
    class I is Int {}; my $b=buf8.new(5,2); $b[0]=I.new(4);
    is ($b[0]).gist, '4', 'class I is Int {}; my $b=buf8.new(5,2); $b[0]=I.new(4)';
}

{
    my $b=buf8.new(5,2); my $c=buf8.new(9); $b[0]=$c[0];
    is ($b[0]).gist, '9', 'my $b=buf8.new(5,2); my $c=buf8.new(9); $b[0]=$c[0]';
}

{
    my $b=buf8.new(5,2); $b[0] = $b[1] + 1;
    is ($b[0]).gist, '3', 'my $b=buf8.new(5,2); $b[0] = $b[1] + 1';
}

{
    my $b=buf8.new(5,2); $b[0] div= 5;
    is ($b[0]).gist, '1', 'my $b=buf8.new(5,2); $b[0] div= 5';
}

{
    my $b=buf8.new(5,2); $b[0,1] = $b[1,0];
    is ($b).gist, 'Buf[uint8]:0x<02 05>', 'my $b=buf8.new(5,2); $b[0,1] = $b[1,0]';
}

{
    my $b=buf8.new(5,2); $b[0,1] »+=» 1;
    is ($b).gist, 'Buf[uint8]:0x<06 03>', 'my $b=buf8.new(5,2); $b[0,1] »+=» 1';
}

{
    my $b=buf8.new(5,2); $b[0,1] X+= 1;
    is ($b).gist, 'Buf[uint8]:0x<06 03>', 'my $b=buf8.new(5,2); $b[0,1] X+= 1';
}

{
    my $b=buf8.new(5,2); $b[0]="".chars;
    is ($b).gist, 'Buf[uint8]:0x<00 02>', 'my $b=buf8.new(5,2); $b[0]="".chars';
}

{
    my $b=buf8.new(5,2); try $b[3]="a";
    is ($b).gist, 'Buf[uint8]:0x<05 02>', 'my $b=buf8.new(5,2); try $b[3]="a"';
}

{
    my $b=buf8.new(5,2); $b[0]++; $b[1]--;
    is ($b).gist, 'Buf[uint8]:0x<06 01>', 'my $b=buf8.new(5,2); $b[0]++; $b[1]--';
}

{
    my $b=buf8.new(5,2); $b[1]="a".ord;
    is ($b).gist, 'Buf[uint8]:0x<05 61>', 'my $b=buf8.new(5,2); $b[1]="a".ord';
}

{
    my $b=buf8.new(5,2); $b[1]=3.7.Int;
    is ($b).gist, 'Buf[uint8]:0x<05 03>', 'my $b=buf8.new(5,2); $b[1]=3.7.Int';
}

{
    my $x=1; my $c=\($x,2); $c[0]=9;
    is ($x).gist, '9', 'my $x=1; my $c=\\($x,2); $c[0]=9';
}

{
    my $x=1; my $c=\($x,2); for $c.list { $_=9; last };
    is ($x).gist, '9', 'my $x=1; my $c=\\($x,2); for $c.list { $_=9; last }';
}

{
    my $x=1; my $c=\(a=>$x); $c<a>=9;
    is ($x).gist, '9', 'my $x=1; my $c=\\(a=>$x); $c<a>=9';
}

{
    my $c=\([1,2],); $c[0][0]=8;
    is ($c).gist, '\\([8, 2])', 'my $c=\\([1,2],); $c[0][0]=8';
}

{
    my $b=buf8.new(1,2); my $x := $b.AT-POS(0); $x=9;
    is ($b).gist, 'Buf[uint8]:0x<09 02>', 'my $b=buf8.new(1,2); my $x := $b.AT-POS(0); $x=9';
}

{
    my $b=<a a>.BagHash; $b.AT-KEY("a") = 9;
    is ($b).gist, 'BagHash(a(9))', 'my $b=<a a>.BagHash; $b.AT-KEY("a") = 9';
}

{
    my $b=<a a>.BagHash; $b.AT-KEY("a")++;
    is ($b).gist, 'BagHash(a(3))', 'my $b=<a a>.BagHash; $b.AT-KEY("a")++';
}

{
    my $b=<a a b>.Bag;
    is ($b<a b c>.map(*+1)).gist, '(3 2 1)', 'my $b=<a a b>.Bag';
}

# vim: expandtab shiftwidth=4
