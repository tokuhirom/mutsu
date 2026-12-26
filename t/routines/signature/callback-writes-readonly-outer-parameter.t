use v6;
use Test;

# A block run by `.map`, `.grep`, `gather` and the like sees the outer variables
# as read-only as they are where it is written (#24377).

plan 25;

dies-ok { ({ sub f($n) { (^3).map({ $n = 1; 1 }).List }; f(5) })().raku }, q｢sub f($n) { (^3).map({ $n = 1; 1 }).List }; f(5)｣;
dies-ok { ({ sub f($n) { (^3).grep({ $n = 1; 1 }).List }; f(5) })().raku }, q｢sub f($n) { (^3).grep({ $n = 1; 1 }).List }; f(5)｣;
dies-ok { ({ sub f($n) { (gather { $n = 1; take 1 }).List }; f(5) })().raku }, q｢sub f($n) { (gather { $n = 1; take 1 }).List }; f(5)｣;
dies-ok { ({ sub f($n) { (^3).first({ $n = 1; 1 }) }; f(5) })().raku }, q｢sub f($n) { (^3).first({ $n = 1; 1 }) }; f(5)｣;
dies-ok { ({ sub f($n) { (3,2).sort({ $n = 1; $_ }).List }; f(5) })().raku }, q｢sub f($n) { (3,2).sort({ $n = 1; $_ }).List }; f(5)｣;
dies-ok { ({ sub f($n) { { $n = 1 }() }; f(5) })().raku }, q｢sub f($n) { { $n = 1 }() }; f(5)｣;
dies-ok { ({ sub f($n) { for ^3 { $n = 1 } }; f(5) })().raku }, q｢sub f($n) { for ^3 { $n = 1 } }; f(5)｣;
dies-ok { ({ sub f($n) { (^3).map({ $n++; 1 }).List }; f(5) })().raku }, q｢sub f($n) { (^3).map({ $n++; 1 }).List }; f(5)｣;
dies-ok { ({ sub f($n) { (^3).map(-> $x { $n = $x }).List }; f(5) })().raku }, q｢sub f($n) { (^3).map(-> $x { $n = $x }).List }; f(5)｣;
is ({ sub f($n is copy) { (^3).map({ $n = $_ }).eager; $n }; f(5) })().raku, q｢2｣, q｢sub f($n is copy) { (^3).map({ $n = $_ }).eager; $n }; f(5)｣;
is ({ sub f($n is rw) { (^3).map({ $n = $_ }).eager; $n }; my $z = 1; f($z); $z })().raku, q｢2｣, q｢sub f($n is rw) { (^3).map({ $n = $_ }).eager; $n }; my $z = 1; f($z); $z｣;
dies-ok { ({ my &f = -> $n { (^3).map({ $n = 1; 1 }).List }; f(5) })().raku }, q｢my &f = -> $n { (^3).map({ $n = 1; 1 }).List }; f(5)｣;
dies-ok { ({ class A { method m($n) { (^3).map({ $n = 1; 1 }).List } }; A.m(5) })().raku }, q｢class A { method m($n) { (^3).map({ $n = 1; 1 }).List } }; A.m(5)｣;
dies-ok { ({ my @r; for 1,2 -> $n { @r.push: (^2).map({ $n = 1; 1 }).List }; @r })().raku }, q｢my @r; for 1,2 -> $n { @r.push: (^2).map({ $n = 1; 1 }).List }; @r｣;
dies-ok { ({ my $n := 5; (^3).map({ $n = 1; 1 }).List })().raku }, q｢my $n := 5; (^3).map({ $n = 1; 1 }).List｣;
is ({ sub f($n) { (^3).map({ my $n = 4; $n = 1; 1 }).List }; f(5) })().raku, q｢(1, 1, 1)｣, q｢sub f($n) { (^3).map({ my $n = 4; $n = 1; 1 }).List }; f(5)｣;
dies-ok { ({ sub f($n) { start { $n = 1 }; }; await f(5) })().raku }, q｢sub f($n) { start { $n = 1 }; }; await f(5)｣;
dies-ok { ({ sub f($n) { (1,2).reduce({ $n = 1; 3 }) }; f(5) })().raku }, q｢sub f($n) { (1,2).reduce({ $n = 1; 3 }) }; f(5)｣;
dies-ok { ({ sub f($n) { (^3).map({ (^2).map({ $n = 1; 1 }).List }).List }; f(5) })().raku }, q｢sub f($n) { (^3).map({ (^2).map({ $n = 1; 1 }).List }).List }; f(5)｣;
dies-ok { ({ sub f($n) { "abc".subst(/b/, { $n = 1; "x" }) }; f(5) })().raku }, q｢sub f($n) { "abc".subst(/b/, { $n = 1; "x" }) }; f(5)｣;
dies-ok { ({ sub f($n) { (lazy gather { $n = 1; take 1 })[0] }; f(5) })().raku }, q｢sub f($n) { (lazy gather { $n = 1; take 1 })[0] }; f(5)｣;
dies-ok { ({ sub f($n) { (1, { $n = 1; 2 } ... 5).List }; f(5) })().raku }, q｢sub f($n) { (1, { $n = 1; 2 } ... 5).List }; f(5)｣;
dies-ok { ({ sub f($n) { (^3).map({ $n .= succ; 1 }).List }; f(5) })().raku }, q｢sub f($n) { (^3).map({ $n .= succ; 1 }).List }; f(5)｣;
dies-ok { ({ sub f($n) { my $m := $n; (^3).map({ $m = 1; 1 }).List }; f(5) })().raku }, q｢sub f($n) { my $m := $n; (^3).map({ $m = 1; 1 }).List }; f(5)｣;
is ({ my $n = 9; sub f($n) { g() }; sub g { (^2).map({ $n = 1; 1 }).List }; f(5) })().raku, q｢(1, 1)｣, q｢my $n = 9; sub f($n) { g() }; sub g { (^2).map({ $n = 1; 1 }).List }; f(5)｣;
