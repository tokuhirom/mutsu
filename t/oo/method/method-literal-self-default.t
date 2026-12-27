use Test;

# `self` in the default or the `where` clause of a parameter of a method
# literal or a `my method` is the invocant of the call (#25027).
plan 14;

{
    my $m = method ($x = self) { $x };
    is 3.$m, 3, 'a method literal';
    is 4.$m, 4, '... called again';
    is 3.$m(5), 5, '... with the argument given';
}
{ my method f($x = self) { $x }; is 3.&f, 3, 'my method' }
{ my $m = method ($x = self + 1, $y = $x * 2) { $y }; is 3.$m, 8, 'a default over a default' }
{ my $m = method (:$x = self) { $x }; is 3.$m, 3, 'a named parameter' }
{ my $m = method ($s: $x = self) { $x }; is 3.$m, 3, 'with a named invocant' }
{
    my $m = method ($x where { $_ > self } = 5) { $x };
    is 3.$m, 5, 'a where clause';
    dies-ok { 3.$m(1) }, '... that refuses';
}
{ my &m = method (@a = self.list) { @a.elems }; is (1, 2).&m, 2, 'an array parameter' }
{
    my class A {
        has $.n = 5;
        method literal { my $m = method ($x = self.n) { $x }; A.new(n => 7).$m }
        method named { my method h($x = self.n) { $x }; A.new(n => 7).&h }
        method both { my method h($y, $x = self.n) { $y ~ $x }; A.new(n => 7).&h(self.n) }
    }
    is A.new.literal, 7, 'inside another method: a method literal';
    is A.new.named, 7, '... a my method';
    is A.new.both, '57', '... whose argument names the outer self';
    my $m = method ($x = $.n) { $x };
    is A.new.$m, 5, '$.n';
}
