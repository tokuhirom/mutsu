use Test;

plan 54;

# Which items of a list method's answer the routine it is given to can write, and what .map of a block that answers its topic hands out.

is do { sub f(@l) { @l[0] = 9 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.batch(2)); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'refused[1 2 3 4]',
    'sub f(@l) { @l[0] = 9 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.batch(2)); $! ?? "refused" !! "ok" }';
is do { sub f(@l) { @l[1] = 5, 6 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.batch(2)); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'refused[1 2 3 4]',
    'sub f(@l) { @l[1] = 5, 6 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.batch(2)); $! ?? "refused" !! "ok" }';
is do { sub f(@l) { @l[0]++ }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.batch(2)); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'refused[1 2 3 4]',
    'sub f(@l) { @l[0]++ }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.batch(2)); $! ?? "refused" !! "ok" }';
is do { sub f(@l) { @l[0] = 9 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotor(2)); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'refused[1 2 3 4]',
    'sub f(@l) { @l[0] = 9 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotor(2)); $! ?? "refused" !! "ok" }';
is do { sub f(@l) { @l[1] = 5, 6 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotor(2)); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'refused[1 2 3 4]',
    'sub f(@l) { @l[1] = 5, 6 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotor(2)); $! ?? "refused" !! "ok" }';
is do { sub f(@l) { @l[0]++ }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotor(2)); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'refused[1 2 3 4]',
    'sub f(@l) { @l[0]++ }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotor(2)); $! ?? "refused" !! "ok" }';
is do { sub f(@l) { @l[0] = 9 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotate); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'ok[1 9 3 4]',
    'sub f(@l) { @l[0] = 9 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotate); $! ?? "refused" !! "ok" }';
is do { sub f(@l) { @l[1] = 5, 6 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotate); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'ok[1 2 (5 6) 4]',
    'sub f(@l) { @l[1] = 5, 6 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotate); $! ?? "refused" !! "ok" }';
is do { sub f(@l) { @l[0]++ }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotate); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'ok[1 3 3 4]',
    'sub f(@l) { @l[0]++ }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotate); $! ?? "refused" !! "ok" }';
is do { sub f($l) { $l[0] = 9 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.batch(2)); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'ok[9 (Any) 3 4]',
    'sub f($l) { $l[0] = 9 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.batch(2)); $! ?? "refused" !! "ok" }';
is do { sub f($l) { $l[1] = 5, 6 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.batch(2)); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'ok[1 2 5 6]',
    'sub f($l) { $l[1] = 5, 6 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.batch(2)); $! ?? "refused" !! "ok" }';
is do { sub f($l) { $l[0]++ }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.batch(2)); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'refused[1 2 3 4]',
    'sub f($l) { $l[0]++ }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.batch(2)); $! ?? "refused" !! "ok" }';
is do { sub f($l) { $l[0] = 9 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotor(2)); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'ok[9 (Any) 3 4]',
    'sub f($l) { $l[0] = 9 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotor(2)); $! ?? "refused" !! "ok" }';
is do { sub f($l) { $l[1] = 5, 6 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotor(2)); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'ok[1 2 5 6]',
    'sub f($l) { $l[1] = 5, 6 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotor(2)); $! ?? "refused" !! "ok" }';
is do { sub f($l) { $l[0]++ }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotor(2)); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'refused[1 2 3 4]',
    'sub f($l) { $l[0]++ }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotor(2)); $! ?? "refused" !! "ok" }';
is do { sub f($l) { $l[0] = 9 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotate); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'ok[1 9 3 4]',
    'sub f($l) { $l[0] = 9 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotate); $! ?? "refused" !! "ok" }';
is do { sub f($l) { $l[1] = 5, 6 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotate); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'ok[1 2 (5 6) 4]',
    'sub f($l) { $l[1] = 5, 6 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotate); $! ?? "refused" !! "ok" }';
is do { sub f($l) { $l[0]++ }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotate); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'ok[1 3 3 4]',
    'sub f($l) { $l[0]++ }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotate); $! ?? "refused" !! "ok" }';
is do { sub f(\l) { l[0] = 9 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.batch(2)); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'ok[9 (Any) 3 4]',
    'sub f(l) { l[0] = 9 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.batch(2)); $! ?? "refused" !! "ok" }';
is do { sub f(\l) { l[1] = 5, 6 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.batch(2)); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'ok[1 2 5 6]',
    'sub f(l) { l[1] = 5, 6 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.batch(2)); $! ?? "refused" !! "ok" }';
is do { sub f(\l) { l[0]++ }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.batch(2)); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'refused[1 2 3 4]',
    'sub f(l) { l[0]++ }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.batch(2)); $! ?? "refused" !! "ok" }';
is do { sub f(\l) { l[0] = 9 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotor(2)); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'ok[9 (Any) 3 4]',
    'sub f(l) { l[0] = 9 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotor(2)); $! ?? "refused" !! "ok" }';
is do { sub f(\l) { l[1] = 5, 6 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotor(2)); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'ok[1 2 5 6]',
    'sub f(l) { l[1] = 5, 6 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotor(2)); $! ?? "refused" !! "ok" }';
is do { sub f(\l) { l[0]++ }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotor(2)); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'refused[1 2 3 4]',
    'sub f(l) { l[0]++ }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotor(2)); $! ?? "refused" !! "ok" }';
is do { sub f(\l) { l[0] = 9 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotate); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'ok[1 9 3 4]',
    'sub f(l) { l[0] = 9 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotate); $! ?? "refused" !! "ok" }';
is do { sub f(\l) { l[1] = 5, 6 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotate); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'ok[1 2 (5 6) 4]',
    'sub f(l) { l[1] = 5, 6 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotate); $! ?? "refused" !! "ok" }';
is do { sub f(\l) { l[0]++ }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotate); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'ok[1 3 3 4]',
    'sub f(l) { l[0]++ }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotate); $! ?? "refused" !! "ok" }';
is do { sub f(@l is copy) { @l[0] = 9 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.batch(2)); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'ok[1 2 3 4]',
    'sub f(@l is copy) { @l[0] = 9 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.batch(2)); $! ?? "refused" !! "ok" }';
is do { sub f(@l is copy) { @l[1] = 5, 6 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.batch(2)); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'ok[1 2 3 4]',
    'sub f(@l is copy) { @l[1] = 5, 6 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.batch(2)); $! ?? "refused" !! "ok" }';
is do { sub f(@l is copy) { @l[0]++ }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.batch(2)); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'refused[1 2 3 4]',
    'sub f(@l is copy) { @l[0]++ }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.batch(2)); $! ?? "refused" !! "ok" }';
is do { sub f(@l is copy) { @l[0] = 9 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotor(2)); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'ok[1 2 3 4]',
    'sub f(@l is copy) { @l[0] = 9 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotor(2)); $! ?? "refused" !! "ok" }';
is do { sub f(@l is copy) { @l[1] = 5, 6 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotor(2)); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'ok[1 2 3 4]',
    'sub f(@l is copy) { @l[1] = 5, 6 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotor(2)); $! ?? "refused" !! "ok" }';
is do { sub f(@l is copy) { @l[0]++ }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotor(2)); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'refused[1 2 3 4]',
    'sub f(@l is copy) { @l[0]++ }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotor(2)); $! ?? "refused" !! "ok" }';
is do { sub f(@l is copy) { @l[0] = 9 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotate); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'ok[1 2 3 4]',
    'sub f(@l is copy) { @l[0] = 9 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotate); $! ?? "refused" !! "ok" }';
is do { sub f(@l is copy) { @l[1] = 5, 6 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotate); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'ok[1 2 3 4]',
    'sub f(@l is copy) { @l[1] = 5, 6 }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotate); $! ?? "refused" !! "ok" }';
is do { sub f(@l is copy) { @l[0]++ }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotate); $! ?? "refused" !! "ok" }; join("", ($r, @a,).map(*.gist)) }, 'ok[1 2 3 4]',
    'sub f(@l is copy) { @l[0]++ }; my @a = 1, 2, 3, 4; my $r = do { try f(@a.rotate); $! ?? "refused" !! "ok" }';
is do { sub f(@l) { .++ for @l }; my @a = 1,2,3; f(@a.map({ $_ })); (@a).gist }, '[2 3 4]',
    'sub f(@l) { .++ for @l }; my @a = 1,2,3; f(@a.map({ $_ }))';
is do { sub f(@l) { @l.raku }; my @a = 1,Int,Slip,"x"; (f(@a.map({ $_ }))).gist }, '(1, Int, Slip, "x")',
    'sub f(@l) { @l.raku }; my @a = 1,Int,Slip,"x"';
is do { sub f(@l) { @l.raku }; my @a = 1,(2,3),[4,5],{a=>1}; (f(@a.map({ $_ }))).gist }, '(1, $(2, 3), $[4, 5], ${:a(1)})',
    'sub f(@l) { @l.raku }; my @a = 1,(2,3),[4,5],{a=>1}';
is do { sub f(@l) { @l.elems }; my @a = 1,2; @a[2] := slip(3,4); (f(@a.map({ $_ }))).gist }, '4',
    'sub f(@l) { @l.elems }; my @a = 1,2; @a[2] := slip(3,4)';
is do { sub f(@l) { @l.raku }; my @a = 1,2; @a[1] := 5; (f(@a.map({ $_ }))).gist }, '(1, 5)',
    'sub f(@l) { @l.raku }; my @a = 1,2; @a[1] := 5';
is do { sub f(@l) { @l[3] }; my @a = 1,2; @a[5] = 7; (f(@a.map({ $_ })).raku).gist }, 'Any',
    'sub f(@l) { @l[3] }; my @a = 1,2; @a[5] = 7';
is do { sub f(@l) { @l[0] := 3; @l.raku }; my @a = 1,2; join("", ((try f(@a.map({ $_ }))).raku, @a,).map(*.gist)) }, 'Nil[1 2]',
    'sub f(@l) { @l[0] := 3; @l.raku }; my @a = 1,2';
is do { my @a = 1,2; my @r := @a.map({ $_ }).List; @r[0] = 5; (@a).gist }, '[5 2]',
    'my @a = 1,2; my @r := @a.map({ $_ }).List; @r[0] = 5';
is do { my @a = 1,2; my @r = @a.map({ $_ }); @r[0] = 5; (@a).gist }, '[1 2]',
    'my @a = 1,2; my @r = @a.map({ $_ }); @r[0] = 5';
is do { my Int @a = 1,2; my $r := @a.map({ $_ }).List; try { $r[0] = "x" }; join("", ($!.^name, @a,).map(*.gist)) }, 'X::TypeCheck::Assignment[1 2]',
    'my Int @a = 1,2; my $r := @a.map({ $_ }).List; try { $r[0] = "x" }';
is do { my $r := (1,2).map({ $_ }).List; try { $r[0] = 5 }; ($!.^name).gist }, 'X::Assignment::RO',
    'my $r := (1,2).map({ $_ }).List; try { $r[0] = 5 }';
is do { my $x = 1; my $r := ($x, 2).map({ $_ }).List; $r[0] = 5; ($x).gist }, '5',
    'my $x = 1; my $r := ($x, 2).map({ $_ }).List; $r[0] = 5';
is do { my @a = 1,2; (@a.map({ $_ }).List[0].VAR.name).gist }, '@a',
    'my @a = 1,2';
is do { my @a = 1,2; my $r := (@a.map({ $_ }).List, 1); @a[0] = 4; ($r).gist }, '((4 2) 1)',
    'my @a = 1,2; my $r := (@a.map({ $_ }).List, 1); @a[0] = 4';
is do { my @a = 1..3; my $r := @a.map({ $_ }).map({ $_ }).List; $r[1] = 9; (@a).gist }, '[1 9 3]',
    'my @a = 1..3; my $r := @a.map({ $_ }).map({ $_ }).List; $r[1] = 9';
is do { my @a = Nil, 1; my $r := @a.map({ $_ }).List; ($r.raku).gist }, '(Any, 1)',
    'my @a = Nil, 1; my $r := @a.map({ $_ }).List';
is do { my @a = 1..3; my @b = @a.map({ $_ }).grep(* > 1); @b[0] = 9; (@a).gist }, '[1 2 3]',
    'my @a = 1..3; my @b = @a.map({ $_ }).grep(* > 1); @b[0] = 9';
is do { my @a = (1,2),(3,4); my $r := @a.map({ $_ }).List; $r[0] = 9; (@a).gist }, '[9 (3 4)]',
    'my @a = (1,2),(3,4); my $r := @a.map({ $_ }).List; $r[0] = 9';
