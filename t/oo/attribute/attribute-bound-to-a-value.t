use v6;
use Test;

# An attribute bound to a value has no container: every later assignment is
# refused, in whatever method or block it is made.
class D {
    has $.y is rw;
    method s($v) { $!y := $v; self }
    method raw(\v) { $!y := v; self }
    method set { $!y = 9 }
    method step { $!y++ }
    method dot { $!y .= reverse }
    method block { my &c = { $!y = 9 }; c() }
    method topic { given $!y { $_ = 9 } }
    method loop { for $!y { $_ = 9 } }
    method rebind { my $n = 4; $!y := $n; $!y = 5; $n }
}

class P { has $.y; method s($v) { $!y := $v; self } }

for <set step block topic loop> -> $m {
    my $d = D.new.s(1);
    dies-ok { $d."$m"() }, "$m: refused for a parameter's value";
    is $d.y, 1, '... which stays';
}
{
    my $d = D.new.s((1, 2));
    dies-ok { $d.set }, 'a List';
    dies-ok { $d.dot }, '... with .= too';
    is-deeply $d.y, (1, 2), '... which stays';
    my $n = 0; $n++ for P.new.s((1, 2)).y;
    is $n, 2, '... and iterates as the List';
    $n = 0; $n++ for P.new.s(1..3).y;
    is $n, 3, '... as a Range does';
}
{
    my @v = 1, 2;
    my $d = D.new.raw(@v);
    dies-ok { $d.set }, 'an Array through \v';
    is @v, (1, 2), '... which stays';
    $d.y = 9;
    is-deeply @v, [9], 'the accessor assigns the Array itself';
    $d.y.push(3);
    is-deeply @v, [9, 3], '... and hands it out';
}
{
    my $d = D.new.s(1);
    is $d.rebind, 5, 'a bind to a variable makes the attribute writable';
    $d.set;
    is $d.y, 9, '... for the other methods too';
    my $e = D.new; $e.set;
    is $e.y, 9, 'another object is not affected';
}
{
    my $v = 1;
    my $d = D.new.raw($v);
    $d.set; is $v, 9, 'a variable through \v is written';
    $d.step; is $v, 10, '... and stepped';
    $d.block; is $v, 9, '... from a block';
}
{
    my %v;
    my $d = D.new.raw(%v<n>);
    $d.y++;
    is-deeply %v, { n => 1 }, '$d.y++ creates a missing element';
    $d.y += 2;
    is-deeply %v, { n => 3 }, '... and += writes it';
}

done-testing;
