use Test;

# `.map({ $_ })` and the other list methods hand out the containers of the
# Array's elements, wherever the list goes (#23332).

plan 26;

{ my @a = 1, 2, 3; $_++ for @a.map({ $_ }); is-deeply @a, [2, 3, 4], 'a for loop' }
{ my @a = 1, 2; my $r := @a.map({ $_ }); $r[0] = 9; is-deeply @a, [9, 2], 'bound to a scalar' }
{ my @a = 1, 2; my @r := @a.map({ $_ }).List; @r[0] = 9; is-deeply @a, [9, 2], 'bound to an array' }
{ my @a = 1, 2; my \l = @a.map({ $_ }); l[1] = 7; is-deeply @a, [1, 7], 'a sigilless variable' }
{ my @a = 1, 2; my $s = @a.map({ $_ }); .++ for @$s; is-deeply @a, [2, 3], 'assigned to a scalar' }
{ my @a = 1, 2; my $m := @a.map({ $_ }); .++ for $m; is-deeply @a, [2, 3], 'a loop over the bound list' }
{ my @a = 1, 2; my $s; $s = @a.map({ $_ }).eager; @a[0] = 5; is-deeply $s.List, (5, 2), 'the list reads the element later' }
{ my @a = 1, 2; my $s := @a.map({ $_ }).cache; $s[0]; @a[0] = 5; is $s[0], 5, '.cache' }
{ my @a = 1, 2; my @b = @a.map({ $_ }); @a[0] = 5; @b[1] = 6; is-deeply (@a, @b), ([5, 2], [1, 6]), 'an array copies' }
{ my %h = a => 1; my $r := %h.values.map({ $_ }); $r[0] = 9; is-deeply %h, %(a => 9), 'the values of a Hash' }
{ my %h = a => 1; my $r := %h.map({ .value }); $r[0] = 9; is-deeply %h, %(a => 9), 'the value of a Pair' }
{ my @a = 1, 2; my $r := @a.map({ if $_ > 1 { $_ } }); $r[0] = 9; is-deeply @a, [1, 9], 'an if' }
{ my @a = 1, 2; my $r := @a.map(-> $x is raw { $x }); $r[0] = 9; is-deeply @a, [9, 2], 'a raw parameter' }
{ my @a = 1, 2; my $x := @a.map({ $_ }).head; $x = 9; is-deeply @a, [9, 2], '.head' }
{ my @a = 1, 2; $_++ for |@a.map({ $_ }); is-deeply @a, [2, 3], 'a slip' }
{ my @a = 1, 2; @a.map({ $_ })».++; is-deeply @a, [2, 3], 'a hyper ++' }
{ my @a = 1, 2; sub f($x is rw) { $x = 9 }; f(@a.map({ $_ })[0]); is-deeply @a, [9, 2], 'an rw argument' }
{ my @a = 1, 2; is @a.map({ $_ })[0].VAR.^name, 'Scalar', '.VAR' }
{ my @a = 1, 2; my $l = (@a.map({ $_ }), 3); $l[0][0] = 7; is-deeply @a, [7, 2], 'in a list literal' }
{ my @a = 1, 2; (@a.map({ $_ }))[0, 1] = 7, 8; is-deeply @a, [7, 8], 'a slice' }
{ my @a = 3, 1; my $r := @a.sort; $r[0] = 9; is-deeply @a, [3, 9], '.sort' }
{ my @a = 1, 2; my $r = @a.reverse; $r[0] = 9; is-deeply @a, [1, 9], '.reverse assigned to a scalar' }
{ my @a = 1, 2; my $r := @a.unique; $r[0] = 9; is-deeply @a, [9, 2], '.unique' }
{ my @a = 1, 2; my $r := @a.map({ $_ + 1 }); dies-ok { $r[0] = 9 }, 'a computed value is no container' }
{ my @a = 1, 2; my $r := @a.map(-> $x { $x }); dies-ok { $r[0] = 9 }, 'a readonly parameter is no container' }
{ my @a = 1, 2; is @a.map({ $_ }).raku, '(1, 2).Seq', '.raku shows the values' }
