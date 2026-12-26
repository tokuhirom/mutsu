use Test;

# https://github.com/tokuhirom/mutsu/issues/24506
# https://github.com/tokuhirom/mutsu/issues/24536
# The result of an assignment is the container that was assigned to, so what
# keeps the result sees a later write.

plan 32;

class C { has $.v is rw }

{ my $c = C.new; my $l = (($c.v = 3), 5); $c.v = 9; is $l, (9, 5), 'an accessor in a list' }
{ my $c = C.new; is-deeply \(($c.v = 3), ($c.v = 5)), \(5, 5), 'in a Capture' }
{ my $c = C.new; my $p = (a => ($c.v = 3)); $c.v = 5; is $p.value, 5, 'in a Pair' }
{ my $c = C.new; my @a = ($c.v = 3), 1; $c.v = 5; is @a, [3, 1], 'an Array copies it' }
{ my $c = C.new; sub f($x is rw) { $x = 8 }; f($c.v = 3); is $c.v, 8, 'passed to an `is rw` parameter' }
{ my $c = C.new; my $z := ($c.v = 6); $z = 7; is $c.v, 7, 'bound' }
{ my $c = C.new; ($c.v = 3) = 4; is $c.v, 4, 'assigned again' }
{ my $c = C.new; is ($c.v = 3)++, 3, 'incremented'; is $c.v, 4, 'in the attribute' }
{ my $c = C.new; is ++($c.v = 3), 4, 'incremented first'; is $c.v, 4, 'in the attribute' }
{ my $c = C.new; ($c.v = 3) += 4; is $c.v, 7, 'an operator assignment' }

{ my @a = 1, 2; is ((@a[0, 1] = 3, 4), (@a[0, 1] = 5, 6)), ((5, 6), (5, 6)), 'slices in a list' }
{ my @a = 1, 2; my $l = (@a[0, 1] = 3, 4); @a[0] = 5; is $l, (5, 4), 'a slice in a scalar' }
{ my @a = 1, 2; my $l := (@a[0, 1] = 3, 4); @a[0] = 5; is $l, (5, 4), 'bound'; $l[1] = 8; is @a, [5, 8], 'and written' }
{ my %h; my $l := (%h<a b> = 3, 4); %h<a> = 5; is $l, (5, 4), 'a hash slice' }
{ my @a = 1, 2; my @l = (@a[0, 1] = 3, 4); @a[0] = 9; is @l, [3, 4], 'an Array copies the values' }
{ my @a = 1, 2; $_++ for (@a[0, 1] = 3, 4); is @a, [4, 5], 'looped over' }
{ my @a = 1, 2; my $i = 0; my $l = (@a[$i++, $i++] = 3, 4); is $i, 2, 'the subscripts run once'; is $l, (3, 4), 'and name the elements' }
{ my @a = 1, 2; my $n = 0; my $l = (@a[0, 1] = (++$n, ++$n)); is $l, (1, 2), 'the value runs once' }

{ my $x = 1; ok $x ~~ { $x = 2; $_ == 2 }, 'a matcher sees its write of the matched variable' }
{ my $x = 1; nok $x !~~ { $x = 2; $_ == 2 }, 'negated' }
{ my $c = C.new(v => 2); ok $c.v ~~ { $c.v = 5; $_ == 5 }, 'of an attribute' }
{ my @a = 1, 2; ok @a[0] ~~ { @a[0] = 9; $_ == 9 }, 'of an element' }
{ my $x = 1; my $r = ''; given $x { when { $x = 4; $_ == 4 } { $r = 'w' }; default { $r = 'd' } }; is $r, 'w', 'in a `when`' }
{ my $x = 1; ok 1 ~~ { $x = 2; $_ == 1 }, 'a write of another variable' }

{ my %h; my $v; $v := %h<a>; given $v { $_ = 4 }; is-deeply %h, {a => 4}, '`given` a variable bound to a missing element' }
{ my %h; my $v := %h<a>; given $v { }; is-deeply %h, {}, 'reading makes no entry' }
{ my @a; my $v := @a[2]; given $v { $_ = 4 }; is @a[2], 4, 'of an array' }
{ my %h; my $v := %h<a><b>; without $v { $_ = 4 }; is-deeply %h, {a => {b => 4}}, 'two levels' }
