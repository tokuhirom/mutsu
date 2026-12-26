use v6;
use Test;

# A topic bound to a value (`$_ := 5`) is read-only until it is bound to a
# container or the block ends.

plan 38;

dies-ok { $_ := 5; $_ = 6; $_ }, q｢$_ := 5; $_ = 6; $_｣;
dies-ok { my $t := 5; $_ := $t; $_ = 6; $_ }, q｢my $t := 5; $_ := $t; $_ = 6; $_｣;
dies-ok { $_ := 5; $_++; $_ }, q｢$_ := 5; $_++; $_｣;
dies-ok { $_ := 5; .=succ; $_ }, q｢$_ := 5; .=succ; $_｣;
dies-ok { $_ := (1,2); $_[0] = 6; $_ }, q｢$_ := (1,2); $_[0] = 6; $_｣;
is-deeply ({ $_ := [1,2]; $_[0] = 6; $_ })().item.raku, q｢$[6, 2]｣, q｢$_ := [1,2]; $_[0] = 6; $_｣;
is-deeply ({ $_ := 5; my $y = 3; $_ := $y; $_ = 6; $y })().item.raku, q｢6｣, q｢$_ := 5; my $y = 3; $_ := $y; $_ = 6; $y｣;
is-deeply ({ my $y = 3; $_ := 5; $_ := $y; $_ = 6; $y })().item.raku, q｢6｣, q｢my $y = 3; $_ := 5; $_ := $y; $_ = 6; $y｣;
dies-ok { $_ := 5; { $_ = 6 }; $_ }, q｢$_ := 5; { $_ = 6 }; $_｣;
dies-ok { $_ := 5; for 1 { $_ = 6 }; $_ }, q｢$_ := 5; for 1 { $_ = 6 }; $_｣;
is-deeply ({ $_ := 5; given my $z = 3 { $_ = 6 }; $_ })().item.raku, q｢5｣, q｢$_ := 5; given my $z = 3 { $_ = 6 }; $_｣;
is-deeply ({ $_ := 5; sub g { $_ = 6; $_ }; g() })().item.raku, q｢6｣, q｢$_ := 5; sub g { $_ = 6; $_ }; g()｣;
is-deeply ({ $_ := 5; my $c = { $_ = 6 }; $c(my $q = 1); $_ })().item.raku, q｢5｣, q｢$_ := 5; my $c = { $_ = 6 }; $c(my $q = 1); $_｣;
dies-ok { for my $q = 1 { $_ := 5; $_ = 6 }; 1 }, q｢for my $q = 1 { $_ := 5; $_ = 6 }; 1｣;
is-deeply ({ my $r; for (my $q = 1), (my $s = 2) { $_++; $r ~= $_; $_ := 5 }; $r })().item.raku, q｢"23"｣, q｢my $r; for (my $q = 1), (my $s = 2) { $_++; $r ~= $_; $_ := 5 }; $r｣;
is-deeply ({ my $q = 1; given $q { $_ := 5 }; $_ = 3; $_ })().item.raku, q｢3｣, q｢my $q = 1; given $q { $_ := 5 }; $_ = 3; $_｣;
is-deeply ({ $_ := 5; "a" ~~ /a/; "b5" ~~ /5/; $_ })().item.raku, q｢5｣, q｢$_ := 5; "a" ~~ /a/; "b5" ~~ /5/; $_｣;
dies-ok { $_ := 5; s/5/6/; $_ }, q｢$_ := 5; s/5/6/; $_｣;
is-deeply ({ my $r = ""; while $r.chars < 2 { $_ := 5; $r ~= $_ }; $_ = 1; $r })().item.raku, q｢"55"｣, q｢my $r = ""; while $r.chars < 2 { $_ := 5; $r ~= $_ }; $_ = 1; $r｣;
is-deeply ({ my @a=1,2; $_ := 5; @a.map({ $_++ }).eager; @a })().item.raku, q｢$[2, 3]｣, q｢my @a=1,2; $_ := 5; @a.map({ $_++ }).eager; @a｣;
is-deeply ({ my @a=1,2; $_ := 5; for @a { $_++ }; @a })().item.raku, q｢$[2, 3]｣, q｢my @a=1,2; $_ := 5; for @a { $_++ }; @a｣;
is-deeply ({ my @a=1,2; $_ := 5; $_++ for @a; @a })().item.raku, q｢$[2, 3]｣, q｢my @a=1,2; $_ := 5; $_++ for @a; @a｣;
is-deeply ({ my @a=1,2; $_ := 5; with @a[0] { $_++ }; @a })().item.raku, q｢$[2, 2]｣, q｢my @a=1,2; $_ := 5; with @a[0] { $_++ }; @a｣;
is-deeply ({ my @a=1,2; $_ := 5; @a[0] andthen $_++; @a })().item.raku, q｢$[2, 2]｣, q｢my @a=1,2; $_ := 5; @a[0] andthen $_++; @a｣;
is-deeply ({ my @a=1,2; $_ := 5; .=succ for @a; @a })().item.raku, q｢$[2, 3]｣, q｢my @a=1,2; $_ := 5; .=succ for @a; @a｣;
is-deeply ({ my @a=1,2; $_ := 5; given @a[0] { .=succ }; $_ := @a[1]; .=succ; @a })().item.raku, q｢$[2, 3]｣, q｢my @a=1,2; $_ := 5; given @a[0] { .=succ }; $_ := @a[1]; .=succ; @a｣;
is-deeply ({ my @a=1,2; $_ := 5; for @a { $_ := 6 }; for @a { $_++ }; @a })().item.raku, q｢$[2, 3]｣, q｢my @a=1,2; $_ := 5; for @a { $_ := 6 }; for @a { $_++ }; @a｣;
is-deeply ({ my @a=1,2; for @a { $_++; $_ := 6 }; @a })().item.raku, q｢$[2, 3]｣, q｢my @a=1,2; for @a { $_++; $_ := 6 }; @a｣;
is-deeply ({ my $r = 0; loop (my $i=0;$i < 2;$i++) { $_ := $i+1; $r += $_ }; $r })().item.raku, q｢3｣, q｢my $r = 0; loop (my $i=0;$i < 2;$i++) { $_ := $i+1; $r += $_ }; $r｣;
is-deeply ({ sub g { $_ := 7; $_ }; g(); $_ = 3; g() + $_ })().item.raku, q｢10｣, q｢sub g { $_ := 7; $_ }; g(); $_ = 3; g() + $_｣;
is-deeply ({ $_ := 5; my $s = "x"; ($s ~~ { $_ eq "x" }) })().item.raku, q｢Bool::True｣, q｢$_ := 5; my $s = "x"; ($s ~~ { $_ eq "x" })｣;
dies-ok { $_ := Nil; $_ = 5; $_ }, q｢$_ := Nil; $_ = 5; $_｣;
dies-ok { $_ := Int; $_ = 5; $_ }, q｢$_ := Int; $_ = 5; $_｣;
is-deeply ({ my %h; $_ := %h<a>; $_ = 5; %h })().item.raku, q｢${:a(5)}｣, q｢my %h; $_ := %h<a>; $_ = 5; %h｣;
is-deeply ({ my $x = 1; $_ := ($x); $_ = 5; $x })().item.raku, q｢5｣, q｢my $x = 1; $_ := ($x); $_ = 5; $x｣;
is-deeply ({ sub f is rw { state $z = 1; $z }; $_ := f(); $_ = 5; f() })().item.raku, q｢5｣, q｢sub f is rw { state $z = 1; $z }; $_ := f(); $_ = 5; f()｣;
is-deeply ({ my $x = 1; $_ := do { $x }; $_ = 5; $x })().item.raku, q｢5｣, q｢my $x = 1; $_ := do { $x }; $_ = 5; $x｣;
is-deeply ({ my $x = 1; $_ := (True ?? $x !! 1); $_ = 5; $x })().item.raku, q｢5｣, q｢my $x = 1; $_ := (True ?? $x !! 1); $_ = 5; $x｣;
