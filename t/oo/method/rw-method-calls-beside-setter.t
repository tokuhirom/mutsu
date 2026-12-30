# `self.w + self.w` where `w` is a user's `is rw` / `is raw` method and the
# class also writes the attribute. The compiler asks for the container of an
# operand a later one could write; such a call replays its site's plan.

use Test;

plan 15;

class RW {
    has $!w = 3;
    has $!v = 4;
    method w is rw { $!w }
    method v { $!v }
    method setw($x) { $!w = $x }
    method bump { $!w++; 100 }
    method area { self.w * self.w + self.v }
    method kept { my $t = self.w + self.v; $t * 2 }
    method pair { (self.w, self.v) }
    method late { self.w + self.bump }
}
class RAW {
    has $!w = 3;
    has $!v = 4;
    method w is raw { $!w }
    method v { $!v }
    method setw($x) { $!w = $x }
    method area { self.w * self.w + self.v }
    method pair { (self.w, self.v) }
}
class Sub1 is RW { method v { 40 } }
class Sub2 is RW { method w is rw { my $x = 7; $x } }

my $o = RW.new;
my $sum = 0;
$sum += $o.area for ^400;
is $sum, 400 * 13, 'two calls of an is rw method and a plain one';
$o.setw(5);
is $o.area, 29, 'the setter is seen';
$o.w = 6;
is $o.area, 40, 'a store through the method is seen';
$sum = 0;
$sum += $o.kept for ^400;
is $sum, 400 * 20, 'the sum kept in a variable';
my $list;
$list = $o.pair for ^400;
is-deeply $list.map(*.Int).List, (6, 4), 'a list of the two';

my $r = RAW.new;
$sum = 0;
$sum += $r.area for ^400;
is $sum, 400 * 13, 'the same with is raw';
$r.setw(1);
is $r.area, 5, 'the setter is seen with is raw';
$list = $r.pair for ^400;
is-deeply $list.map(*.Int).List, (1, 4), 'a list of the two with is raw';

my $s1 = Sub1.new;
my $s2 = Sub2.new;
my @got;
for ^400 { @got.push($s1.area + $s2.area) }
is @got.unique.join(','), '102', 'two subclasses at the same site';
is $s1.area, 49, 'the first subclass';
is $s2.area, 53, 'the second subclass';

my $l = RW.new;
my @late = (^50).map: { $l.setw(3); $l.late };
is @late.unique.elems, 1, 'a later write gives the same answer every time';
is @late[0], 104, 'and it is the written value';

my $h = RW.^find_method('w').wrap(method { callsame });
is $o.area, 40, 'a wrapped method gives the same value';
RW.^find_method('w').unwrap($h);
is $o.area, 40, 'and after the unwrap';
