use v6;
use Test;

# The topic of the right side of `andthen`, `orelse` and `notandthen` is the
# container of the left side, and an assignment used as a target answers the
# container it assigned to (#23890).

plan 57;

is-deeply ({ my @a = 1,2; (@a[0] = 5) andthen $_ = 6; @a })().item.raku, q｢$[6, 2]｣, q｢my @a = 1,2; (@a[0] = 5) andthen $_ = 6; @a｣;
is-deeply ({ my @a = 1,2; ((@a[0] = 5) = 6) = 7; @a })().item.raku, q｢$[7, 2]｣, q｢my @a = 1,2; ((@a[0] = 5) = 6) = 7; @a｣;
is-deeply ({ my @a = [1,2],[3,4]; my $i = 0; my $x := (@a[$i++][$i++] += 5); $x = 9; @a })().item.raku, q｢$[[1, 9], [3, 4]]｣, q｢my @a = [1,2],[3,4]; my $i = 0; my $x := (@a[$i++][$i++] += 5); $x = 9; @a｣;
is-deeply ({ my $x; ($x = 5) andthen $_ = 6; $x })().item.raku, q｢6｣, q｢my $x; ($x = 5) andthen $_ = 6; $x｣;
is-deeply ({ my %h; (%h<a> = 5) andthen $_ = 6; %h })().item.raku, q｢${:a(6)}｣, q｢my %h; (%h<a> = 5) andthen $_ = 6; %h｣;
is-deeply ({ my $x; (($x = 5) = 6) = 7; $x })().item.raku, q｢7｣, q｢my $x; (($x = 5) = 6) = 7; $x｣;
is-deeply ({ my @a = 1,2; (@a[0] = 5) = 6; @a })().item.raku, q｢$[6, 2]｣, q｢my @a = 1,2; (@a[0] = 5) = 6; @a｣;
is-deeply ({ my %h; ((%h<a> = 5) = 6) = 7; %h })().item.raku, q｢${:a(7)}｣, q｢my %h; ((%h<a> = 5) = 6) = 7; %h｣;
is-deeply ({ my @a = [1,2],[3,4]; my $x := (@a[0][1] += 5); $x = 9; @a })().item.raku, q｢$[[1, 9], [3, 4]]｣, q｢my @a = [1,2],[3,4]; my $x := (@a[0][1] += 5); $x = 9; @a｣;
is-deeply ({ my @a = [1,2],[3,4]; my $x := (@a[0][1] = 5); $x = 9; @a })().item.raku, q｢$[[1, 9], [3, 4]]｣, q｢my @a = [1,2],[3,4]; my $x := (@a[0][1] = 5); $x = 9; @a｣;
is-deeply ({ my @a = 1,2; my $i = 0; my $x := (@a[$i++] += 5); $x = 9; @a })().item.raku, q｢$[9, 2]｣, q｢my @a = 1,2; my $i = 0; my $x := (@a[$i++] += 5); $x = 9; @a｣;
dies-ok { my @a = 1,2; my $x := (@a[0]++); $x = 9; @a }, q｢my @a = 1,2; my $x := (@a[0]++); $x = 9; @a｣;
dies-ok { my @a = 1,2; my $x := (++@a[0]); $x = 9; @a }, q｢my @a = 1,2; my $x := (++@a[0]); $x = 9; @a｣;
is-deeply ({ my @a = 1,2; (@a[0] += 5) andthen $_ = 6; @a })().item.raku, q｢$[6, 2]｣, q｢my @a = 1,2; (@a[0] += 5) andthen $_ = 6; @a｣;
is-deeply ({ my @a = 1,2; (@a[0] //= 5) andthen $_ = 6; @a })().item.raku, q｢$[6, 2]｣, q｢my @a = 1,2; (@a[0] //= 5) andthen $_ = 6; @a｣;
is-deeply ({ my @a = 1,2; with (@a[0] = 5) { $_ = 6 }; @a })().item.raku, q｢$[6, 2]｣, q｢my @a = 1,2; with (@a[0] = 5) { $_ = 6 }; @a｣;
is-deeply ({ my @a = 1,2; given (@a[0] = 5) { $_ = 6 }; @a })().item.raku, q｢$[6, 2]｣, q｢my @a = 1,2; given (@a[0] = 5) { $_ = 6 }; @a｣;
is-deeply ({ my @a = 1,2; (@a[0] = 5).=succ; @a })().item.raku, q｢$[6, 2]｣, q｢my @a = 1,2; (@a[0] = 5).=succ; @a｣;
is-deeply ({ my @a = 1,2; (@a[0] = 5)++; @a })().item.raku, q｢$[6, 2]｣, q｢my @a = 1,2; (@a[0] = 5)++; @a｣;
is-deeply ({ my @a = 1,2; $_ = 6 with @a[0] = 5; @a })().item.raku, q｢$[6, 2]｣, q｢my @a = 1,2; $_ = 6 with @a[0] = 5; @a｣;
is-deeply ({ my @a = 1,2; @a[0] andthen $_ = 6; @a })().item.raku, q｢$[6, 2]｣, q｢my @a = 1,2; @a[0] andthen $_ = 6; @a｣;
is-deeply ({ my $x = 1; $x andthen $_ = 6; $x })().item.raku, q｢6｣, q｢my $x = 1; $x andthen $_ = 6; $x｣;
is-deeply ({ my $x = 5; $x andthen .=succ; $x })().item.raku, q｢6｣, q｢my $x = 5; $x andthen .=succ; $x｣;
is-deeply ({ my $x = "ab"; $x andthen s/a/z/; $x })().item.raku, q｢"zb"｣, q｢my $x = "ab"; $x andthen s/a/z/; $x｣;
is-deeply ({ my $x; $x orelse $_ = 6; $x })().item.raku, q｢6｣, q｢my $x; $x orelse $_ = 6; $x｣;
is-deeply ({ my @a = 1,2; @a[5] orelse $_ = 6; @a })().item.raku, q｢$[1, 2, Any, Any, Any, 6]｣, q｢my @a = 1,2; @a[5] orelse $_ = 6; @a｣;
is-deeply ({ my %h; %h<k> orelse $_ = 6; %h })().item.raku, q｢${:k(6)}｣, q｢my %h; %h<k> orelse $_ = 6; %h｣;
is-deeply ({ my $x; $x notandthen $_ = 6; $x })().item.raku, q｢6｣, q｢my $x; $x notandthen $_ = 6; $x｣;
is-deeply ({ my $x = 1; my $y = 2; $x andthen $y andthen $_ = 6; "$x $y" })().item.raku, q｢"1 6"｣, q｢my $x = 1; my $y = 2; $x andthen $y andthen $_ = 6; "$x $y"｣;
is-deeply ({ my $x; my $y; $x orelse $y orelse $_ = 6; "{$x//0} {$y//0}" })().item.raku, q｢"0 6"｣, q｢my $x; my $y; $x orelse $y orelse $_ = 6; "{$x//0} {$y//0}"｣;
is-deeply ({ my $x; my $y; $x notandthen $y notandthen $_ = 6; "{$x//0} {$y//0}" })().item.raku, q｢"0 6"｣, q｢my $x; my $y; $x notandthen $y notandthen $_ = 6; "{$x//0} {$y//0}"｣;
is-deeply ({ $_ = 3; my $x = 1; my $r = ($x andthen $_ = 6); "$r $x $_" })().item.raku, q｢"6 6 3"｣, q｢$_ = 3; my $x = 1; my $r = ($x andthen $_ = 6); "$r $x $_"｣;
is-deeply ({ $_ = 3; my $x = 1; $x andthen $_ = 6; $_ = 9; "$x $_" })().item.raku, q｢"6 9"｣, q｢$_ = 3; my $x = 1; $x andthen $_ = 6; $_ = 9; "$x $_"｣;
dies-ok { my $x = 1; my $r := ($x andthen $_ = 6); $r = 8; $x }, q｢my $x = 1; my $r := ($x andthen $_ = 6); $r = 8; $x｣;
is-deeply ({ my $x = 1; $x andthen $_++; $x })().item.raku, q｢2｣, q｢my $x = 1; $x andthen $_++; $x｣;
is-deeply ({ my $x = 1; $x andthen { $_ = 7 }; $x })().item.raku, q｢7｣, q｢my $x = 1; $x andthen { $_ = 7 }; $x｣;
is-deeply ({ my $x = 1; $x andthen -> $y is rw { $y = 7 }; $x })().item.raku, q｢7｣, q｢my $x = 1; $x andthen -> $y is rw { $y = 7 }; $x｣;
is-deeply ({ class A { has $.a is rw = 1 }; my $o = A.new; $o.a andthen $_ = 6; $o.a })().item.raku, q｢6｣, q｢class A { has $.a is rw = 1 }; my $o = A.new; $o.a andthen $_ = 6; $o.a｣;
is-deeply ({ my @a = 1,2; @a andthen $_[0] = 6; @a })().item.raku, q｢$[6, 2]｣, q｢my @a = 1,2; @a andthen $_[0] = 6; @a｣;
is-deeply ({ my $x = 1; ($x orelse $_ = 6); $x })().item.raku, q｢1｣, q｢my $x = 1; ($x orelse $_ = 6); $x｣;
is-deeply ({ my $x = 1; ($x += 4) andthen $_ = 6; $x })().item.raku, q｢6｣, q｢my $x = 1; ($x += 4) andthen $_ = 6; $x｣;
is-deeply ({ my $x = 1; ($x andthen $_ = Nil).raku })().item.raku, q｢"Any"｣, q｢my $x = 1; ($x andthen $_ = Nil).raku｣;
dies-ok { my $x = 1; my $c = ($x andthen ($_ = 6; { $_ })); $x ~ $c.() }, q｢my $x = 1; my $c = ($x andthen ($_ = 6; { $_ })); $x ~ $c.()｣;
is-deeply ({ my $x = Int; ($x orelse 5).raku ~ $x.raku })().item.raku, q｢"5Int"｣, q｢my $x = Int; ($x orelse 5).raku ~ $x.raku｣;
is-deeply ({ my $x = 1; ($x andthen $_ andthen $_ = 4); $x })().item.raku, q｢4｣, q｢my $x = 1; ($x andthen $_ andthen $_ = 4); $x｣;
is-deeply ({ my @a = 1,2; for @a { $_ andthen $_ = 6 }; @a })().item.raku, q｢$[6, 6]｣, q｢my @a = 1,2; for @a { $_ andthen $_ = 6 }; @a｣;
is-deeply ({ my @a = 1,2; for @a { $_ andthen $_++ }; @a })().item.raku, q｢$[2, 3]｣, q｢my @a = 1,2; for @a { $_ andthen $_++ }; @a｣;
is-deeply ({ my $x=1; my $y=2; { $_ := $x; { $_ := $y; $_ = 6 } }; "$x $y" })().item.raku, q｢"1 6"｣, q｢my $x=1; my $y=2; { $_ := $x; { $_ := $y; $_ = 6 } }; "$x $y"｣;
is-deeply ({ my $x=1; my $y=2; { $_ := $x;  $_ := $y; $_ = 6 }; "$x $y" })().item.raku, q｢"1 6"｣, q｢my $x=1; my $y=2; { $_ := $x;  $_ := $y; $_ = 6 }; "$x $y"｣;
is-deeply ({ my $x=1; my $y=2; do { $_ := $x; do { $_ := $y; $_ = 6 } }; "$x $y" })().item.raku, q｢"1 6"｣, q｢my $x=1; my $y=2; do { $_ := $x; do { $_ := $y; $_ = 6 } }; "$x $y"｣;
is-deeply ({ my $x=1; my $y=2; my $t := $x; do { $_ := $t; my $u := $y; do { $_ := $u; $_ = 6 } }; "$x $y" })().item.raku, q｢"1 6"｣, q｢my $x=1; my $y=2; my $t := $x; do { $_ := $t; my $u := $y; do { $_ := $u; $_ = 6 } }; "$x $y"｣;
is-deeply ({ my @a = 1; my $t := @a[3]; { $_ := $t; $_ = 6 }; @a })().item.raku, q｢$[1, Any, Any, 6]｣, q｢my @a = 1; my $t := @a[3]; { $_ := $t; $_ = 6 }; @a｣;
is-deeply ({ my @a = 1; { $_ := @a[3]; $_ = 6 }; @a })().item.raku, q｢$[1, Any, Any, 6]｣, q｢my @a = 1; { $_ := @a[3]; $_ = 6 }; @a｣;
is-deeply ({ my @a = 1; my $t := @a[3]; my $u := $t; $u = 6 ; @a })().item.raku, q｢$[1, Any, Any, 6]｣, q｢my @a = 1; my $t := @a[3]; my $u := $t; $u = 6 ; @a｣;
is-deeply ({ my @a = 1; my $t := @a[3]; $t = 6 ; @a })().item.raku, q｢$[1, Any, Any, 6]｣, q｢my @a = 1; my $t := @a[3]; $t = 6 ; @a｣;
is-deeply ({ my @a = 1; with @a[3] { } else { $_ = 6 }; @a })().item.raku, q｢$[1, Any, Any, 6]｣, q｢my @a = 1; with @a[3] { } else { $_ = 6 }; @a｣;
is-deeply ({ my @a = 1; $_ = 6 without @a[3]; @a })().item.raku, q｢$[1, Any, Any, 6]｣, q｢my @a = 1; $_ = 6 without @a[3]; @a｣;
