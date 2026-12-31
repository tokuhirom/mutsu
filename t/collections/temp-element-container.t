use Test;

# `temp` and `let` of an element save the element's container: a container
# stored in its place meanwhile stays.

plan 22;

{ my @a = 1, 2; { temp @a[0] = 9; @a = 5, 6; }; is-deeply @a, [5, 6], 'an assignment of the array is kept'; }
{ my @a = 1, 2; { let @a[0] = 9; @a = 5, 6; Nil }; is-deeply @a, [5, 6], '... after a let that is undone'; }
{ my @a = 1, 2, 3; { temp @a[0] = 9; @a.shift; }; is-deeply @a, [2, 3], 'a shifted element is not written back'; }
{ my @a = 1, 2, 3; { temp @a[1] = 9; @a = @a.reverse; }; is-deeply @a, [3, 9, 1], 'the reversed copy keeps the value it was made of'; }
{ my @a = 1, 2; { temp @a[0] = 9; @a[0] := 7; }; is-deeply @a.List, (7, 2), 'a bound element stays bound'; }
{ my %h = a => 1; { temp %h<a> = 9; %h = b => 2; }; is-deeply %h, {b => 2}, 'an assignment of the hash is kept'; }
{ my %h = a => 1; { temp %h<a> = 9; %h<a>:delete; }; is-deeply %h, {}, 'a deleted key stays deleted'; }
{ my %h = a => 1; { temp %h<a> = 9; %h<a>:delete; %h<a> = 4; }; is-deeply %h, {a => 4}, '... and its new container is another one'; }
{ my %h = a => 1; sub f { %h = b => 2 }; { temp %h<a> = 9; f; }; is-deeply %h, {b => 2}, 'the same through a sub'; }
{ my @a = 1, 2; try { let @a[0] = 9; @a.shift; die }; is-deeply @a, [2], 'the same for a block that dies'; }

{ my @a = 1, 2, 3; { temp @a[1] = 9; is-deeply @a, [1, 9, 3], 'the value inside the block'; }; is-deeply @a, [1, 2, 3], '... and after it'; }
{ my @a = 1, 2; my $r := @a[0]; { temp @a[0] = 9; is $r, 9, 'a name bound to the element sees it'; }; is $r, 1, '... and its end'; }
{ my Int %h = a => 1; { temp %h<a> = 5; }; is-deeply %h, (my Int % = a => 1), 'a typed hash'; }
{ my int @a = 1, 2; { temp @a[0] = 9; @a[1] = 3; }; is-deeply @a.List, (1, 3), 'a native array'; }
{ my @a[2] = 1, 2; { temp @a[0] = 9; @a[1] = 3; }; is-deeply @a.List, (1, 3), 'a shaped array'; }
{ my %h = a => 1; { temp %h<a> = 9; }; my %c = %h; %c<a> = 5; is-deeply %h, {a => 1}, 'a copy made afterwards is a copy'; }

# An element of a List is a value, however the subscript names it.
{ my @a := 1, 2, 3; dies-ok { temp @a[*-1] = 9 }, 'a value of a List, counted from the end'; is-deeply @a, (1, 2, 3), '... stays'; }
{ my $x = 3; my @a := 1, 2, $x; { temp @a[*-1] = 9; is $x, 9, 'a variable in a List'; }; is $x, 3, '... gets its value back'; }
