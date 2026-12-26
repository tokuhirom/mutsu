use v6;
use Test;

# The elements of a `|c` Capture are the containers of the arguments.

plan 23;

{ my $x = 1; my &rd = -> |c { c[0] }; rd($x) = 5; is $x, 5, 'a block answers the container'; }
{ my $x = 1; my &rd = -> |c { c<a> }; rd(a => $x) = 5; is $x, 5, 'a named argument'; }
{ my $x = 1; my &rd = -> |c { c<x> }; rd(:$x) = 5; is $x, 5, ':$x'; }
{ my @a = 1, 2; my &rd = -> |c { c[0] }; rd(@a[1]) = 5; is-deeply @a, [1, 5], 'an element'; }
{ my ($x, $y) = 1, 2; my &rd = -> |c { c[1] }; rd($x, $y) = 5; is "$x $y", '1 5', 'the second argument'; }
{ my $x = 1; my &rd = -> |c { c[0] }; $_++ for rd($x); is $x, 2, 'a loop'; }
{ my $x = 1; my &rd = -> |c { c[0] }; my $y = rd($x); $y = 3; is $x, 1, 'an assignment copies'; }
{ my $x = 1; my &rd = -> |c { c[0] }; my @r; @r.push: rd($x); $x = 2; is-deeply @r, [1], 'and so does .push'; }

{ my $*d = 1; my &set = -> |c { c[0] = 9 }; set($*d); is $*d, 9, 'a dynamic variable'; }
{ my $*d = 1; my sub f(|c) { c[0]++ }; f($*d); is $*d, 2, 'in a sub'; }
{ my $*d = 1; my sub f(|c) { c<a> = 4 }; f(a => $*d); is $*d, 4, 'a named one'; }
{ my $*d = 1; my sub f(|c) { c<d> = 4 }; f(:$*d); is $*d, 4, ':$*d'; }
{ my $*d = 1; my sub h($y is rw) { $y = 4 }; my sub f(|c) { h(|c) }; f($*d); is $*d, 4, 'a forwarded capture'; }
{ my $*d = 1; my sub f(|c) { $*d = 7; c[0] }; is f($*d), 7, 'the capture sees a write to the variable'; }
{ my $*d = 1; my sub f(|c) { c[0] = 8 }; my sub g { f($*d) }; g; is $*d, 8, 'a variable of an outer caller'; }
{ my $*d = 1; my sub f(|c) { c[0] = 8 }; my sub g { my $*d = 2; f($*d); $*d }; is g(), 8, 'the innermost one'; is $*d, 1, 'not the outer one'; }

{ my &r = -> |c { c[5] }; is-deeply r(1), Nil, 'a missing element'; }
{ my &r = -> |c { c[0] }; dies-ok { r(3) = 5 }, 'a value has no container'; }

{ my $x = 1; my &r = -> |c { c[*-1] }; r(2, $x) = 5; is $x, 5, 'c[*-1]'; }
{ my %h = a => 1; my &r = -> |c { c<h><a> }; r(:%h) = 5; is-deeply %h, { a => 5 }, 'an element of a named argument'; }
{ my %seen; my $code = sub (*@p, *%n) is rw { %seen = %n; my $ = 1 }; my $x = 1;
  $code(3, a => $x, :b) = 5; is-deeply %seen, { a => 1, b => True }, 'named arguments of an assigned call';
  $code((a => 1)) = 5; is-deeply %seen, {}, 'a Pair in parentheses is positional'; }
