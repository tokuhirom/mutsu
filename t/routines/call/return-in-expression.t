use Test;

# `return` as a term (`$x or return $y`) is the statement's own control
# transfer: it leaves the routine with the value the statement would.

plan 24;

sub or-false($x) { $x or return False; 5 }
is or-false(0), False, '`or return VALUE` returns the value';
is or-false(1), 5, '... and goes on when the left side is true';

sub and-pair($x) { $x == 1 and return a => 1; 5 }
is-deeply and-pair(1), (a => 1), 'a pair is the returned value, not a named argument';

sub defined-or($x) { $x // return; 5 }
is-deeply defined-or(Any), Nil, '`// return` returns Nil';

sub ternary($x) { my $y = 1 + ($x ?? 2 !! return 'none'); $y }
is ternary(0), 'none', 'a return inside an operand leaves the routine';
is ternary(1), 3, '... and the other branch is the operand';

sub in-list($x) { my @a = 1, 2, ($x or return 'left'), 4; @a.join(',') }
is in-list(0), 'left', 'a return inside a list';
is in-list(7), '1,2,7,4', '... and the list without it';

sub two-values($x) { $x or return 1, 2; 5 }
is-deeply two-values(0), (1, 2), 'several values are a list';

sub slip-value($x) { my @a = 1, 2; $x or return |@a; 5 }
is-deeply slip-value(0), (1, 2), 'a slipped array is a list';

sub typed($x --> Int) { $x or return 'a'; 5 }
throws-like { typed(0) }, X::TypeCheck::Return, 'the return type is checked';

sub definite($x --> 42) { $x or return; }
is definite(0), 42, 'a definite return value is kept';

sub from-loop($n) { my $s = 0; for ^5 { $_ == $n and return "at $s"; $s += $_ }; 'end' }
is from-loop(3), 'at 3', 'a return in a loop body leaves the routine';
is from-loop(9), 'end', '... and the loop ends without it';

sub from-map($n) { my @r = (1..5).map({ $_ == $n and return "map $_"; $_ }); @r.join }
is from-map(3), 'map 3', 'a return in a map block leaves the routine';
is from-map(9), '12345', '... and the map ends without it';

sub from-try($x) { try { $x or return 'in' }; 'out' }
is from-try(0), 'in', 'a return in a try block leaves the routine';

class A {
    has $.v = 3;
    method self-or($x) { $x or return self; $x }
    method count($x) { $x && $!v or return 0; $!v }
}
is A.new.self-or(0).v, 3, 'a method returns self';
my $a = A.new;
my $sum = 0;
for ^2000 { $sum += $a.count($_ % 2) }
is $sum, 3000, 'the same in a hot method, on both branches';

sub rebound($x) { my &return = sub ($v) { $v + 1000 }; my $r = ($x or return 5); "r $r" }
is rebound(0), 'r 1005', 'a rebound &return gives the term its value';
is rebound(3), 'r 3', '... and is not called for a true left side';

{
    my sub return($v) { "mine $v" }
    sub calls($x) { my $r = $x || return(3); "got $r" }
    is calls(0), 'got mine 3', 'a routine named return is called';
}

my $pointy = -> $x { $x or return 'block'; 5 };
is $pointy(1), 5, 'a pointy block without its return';
throws-like { $pointy(0) }, X::ControlFlow::Return, 'a return no routine encloses is an error';
