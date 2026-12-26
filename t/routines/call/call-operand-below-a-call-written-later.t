use v6;
use Test;

# Rakudo passes the container of an operand, so a write made by a later
# operand shows in it. An accessor below the operand still runs once (#23342).

plan 37;

sub p($a, $b) { "$a $b" }
class C { has $.v is rw }
class L { has @.v is rw; has %.h is rw }

{
    my $c = C.new(v => 2);
    is p(($c.v = 3), ($c.v = 7)), '7 7', 'accessor assignments as arguments';
    is ($c.v = 3) + ($c.v = 7), 14, '... as operands';
    is (($c.v = 3), ($c.v = 7)).gist, '(7 7)', '... as list elements';
    my @a = ($c.v = 3), ($c.v = 7);
    is-deeply @a, [7, 7], '... in a list assigned to an array';
    is p($c.v.item, ($c.v = 9)), '9 9', '.item of an accessor';
    is $c.v.item + ($c.v = 5), 10, '... as an operand';
}

{
    my $c = C.new(v => [1, 2]);
    is p($c.v[0], ($c.v[0] = 7)), '7 7', 'an element below an accessor';
    is $c.v[0] + ($c.v[0] = 8), 16, '... as an operand';
    is p($c.v[0].item, ($c.v[0] = 9)), '9 9', '... with .item';
    sub w($a is rw, $b) { $a = 4; "$a $b" }
    is w($c.v[0], ($c.v[0] = 7)), '4 7', '... for an `is rw` parameter';
    is $c.v[0], 4, '... which writes the element';
    my $n = C.new(v => { a => [1] });
    is p($n.v<a>[0], ($n.v<a>[0] = 7)), '7 7', 'a nested element';
}

{
    my $l = L.new(v => [2, 3], h => { a => 1 });
    is p($l.v[0], ($l.v[0] = 7)), '7 7', 'an element of an array attribute';
    is p($l.h<a>, ($l.h<a> = 7)), '7 7', 'a value of a hash attribute';
}

{
    class D { has $.c }
    my $d = D.new(c => C.new(v => 2));
    is p(($d.c.v = 3), ($d.c.v = 8)), '8 8', 'an accessor of an accessor';
}

{
    my $calls = 0;
    class N { has $!v = [1]; method v is rw { $calls++; $!v } }
    my $n = N.new;
    is p($n.v[0], ($n.v[0] = 7)), '7 7', 'a method that returns its attribute';
    is $calls, 2, '... runs once for each time it is written';
    $calls = 0;
    is p(($n.v = 3), ($n.v = 7)), '7 7', '... when it is assigned to';
    is $calls, 2, '... too';
}

{
    my @x = 1;
    is p((@x[0] = 3), (@x[0] = 7)), '7 7', 'element assignments as arguments';
    is (@x[0] = 3) + (@x[0] = 9), 18, '... as operands';
    my %h;
    is (%h<a> = 3) + (%h<a> = 7), 14, 'assignments to a hash element';
    is (%h<a> = 3) ~ (%h<b> = 7), '37', 'assignments to two elements';
}

{
    my $x = 1;
    is-deeply {a => $x, b => ($x = 2)}, {a => 2, b => 2}, 'a value of a hash composer';
    my $h = {:$x, b => ($x = 3)};
    is-deeply $h, {x => 3, b => 3}, '... written `:$x`';
    $x = 5;
    is $h<x>, 3, 'the hash keeps values';
    my $c = C.new(v => 2);
    is-deeply {a => $c.v, b => ($c.v = 7)}, {a => 7, b => 7}, '... from an accessor';
    is-deeply {a => ($c.v = 4), b => ($c.v = 8), c => 1}, {a => 8, b => 8, c => 1},
        '... from an accessor assignment';
    my @a = 1, 2;
    is-deeply {a => @a[0], b => (@a[0] = 7)}, {a => 7, b => 7}, '... from an element';
}

{
    my $x = 1;
    ok $x ~~ ($x = 2), 'the left side of a smartmatch';
    $x = 1;
    nok $x !~~ ($x = 2), '... of a negated one';
    my $c = C.new(v => 2);
    ok $c.v ~~ ($c.v = 7), '... an accessor';
    my @a = 1, 2;
    ok @a[0] ~~ (@a[0] = 5), '... an element';
    $x = 1;
    sub f { $x = 2; 2 }
    ok $x ~~ f(), '... written by a call';
    given 5 {
        $x = 1;
        ok $x ~~ ($x = $_), 'the right side reads the outer topic';
        is $_, 5, '... which stays';
    }
    $x = 1;
    ok $x =:= ($x = 2), '=:= compares containers';
}
