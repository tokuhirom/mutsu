use Test;

# A closure calls the routine that is visible where it is written, also when
# it is called from a block with a routine of the same name (#26024).

plan 29;

# Each case is a program of its own: the routines are the unit's.
sub prints($code, $expected, $name) {
    is run($*EXECUTABLE, '-e', $code, :out).out.slurp(:close), $expected, $name;
}

my $hide = '{ my $x = "b"; my sub q { $x }; print $c(), q() }; print $c()';
prints 'sub q { "o" }; my $c = { q() }; ' ~ $hide, 'obo', 'a closure of the mainline';
prints 'sub q { "o" }; my $c = sub { q() }; ' ~ $hide, 'obo', 'an anonymous sub';
prints 'sub q { "o" }; my $c = { { q() }() }; ' ~ $hide, 'obo', 'a block in a closure';
prints 'sub q { "o" }; my $c = { &q() }; ' ~ $hide, 'obo', '&q';
prints 'sub q { "o" }; my $c = { EVAL "q()" }; ' ~ $hide, 'obo', 'EVAL';
prints 'sub q { "o" }; my $c = { (1, 2).map({ q() }).join }; ' ~ $hide, 'oobo' ~ 'o', 'map';
prints 'sub q { "o" }; my $s = (1, 2).map({ q() }); { my sub q { "b" }; print $s.join, q() }', 'oob',
    'a lazy map that the block runs';
prints 'sub q { "o" }; my $c = { q() }; for 1..2 { my $x = "b$_"; my sub q { $x }; print $c(), q() }',
    'ob1ob2', 'a loop';
prints 'sub q { "o" }; my $c = { q() }; if 1 { my sub q { "b" }; print $c(), q() }', 'ob', 'an if block';
prints 'sub q { "o" }; my $c = { q() }; { our sub q { "b" }; print $c(), q() }', 'ob', 'an our sub';
prints 'sub q { "o" }; my $c = { q() }; { my sub q { "b" }; print await start { $c() ~ q() } }', 'ob', 'a thread';
prints 'sub q { "o" }; my $c = { q() }; { my sub q { "b" }; my $d = { q() }; { my sub q { "c" }; print $c(), $d(), q() } }',
    'obc', 'three routines of the name';
prints 'class C { method m { q() } }; sub q { "o" }; { my sub q { "b" }; print C.m, q() }', 'ob', 'a method';
prints 'multi q(Int) { "i" }; multi q(Str) { "s" }; my $c = { q(1) ~ q("") }; { my sub q($) { "b" }; print $c(), q(1) }',
    'isb', 'a multi';
prints 'sub infix:<foo>($a, $b) { "o" }; my $c = { 1 foo 2 }; { my sub infix:<foo>($a, $b) { "b" }; print $c(), 1 foo 2 }',
    'ob', 'an operator';
prints 'my token q { a }; my $c = { so "a" ~~ /^<q>$/ }; { my token q { b }; print $c(), so "b" ~~ /^<q>$/ }',
    'TrueTrue', 'a token';

# A named sub of a block holds the routines beside it in the same way.
prints '{ sub q { "o" }; sub g { q() }; { my sub q { "b" }; print g(), q() }; print g() }', 'obo',
    'a sub of a block';
prints '{ sub g { q() }; sub q { "o" }; { my sub q { "b" }; print g(), q() } }', 'ob', 'declared before it';
prints 'sub q { "o" }; { sub g { q() }; { my sub q { "b" }; print g(), q() } }', 'ob', 'that calls one of the mainline';
prints 'sub w($v) { { sub q { "o$v" }; sub g { q() }; { my sub q { "b" }; print g(), q() } } }; w(1); w(2); w(3)',
    'o1bo2bo3b', 'in a routine';
prints 'my @g; for 1..3 -> $v { sub q { "o$v" }; sub g { q() }; @g.push: &g; { my sub q { "b" }; print g() } }; print @g.map({ $_() }).join',
    'o1o2o3o1o2o3', 'in a loop, each with its own';
prints '{ sub even($n) { $n ?? odd($n - 1) !! "e" }; sub odd($n) { $n ?? even($n - 1) !! "o" }; { my sub odd($n) { "b" }; print even(4), odd(1) } }',
    'eb', 'two that call each other';
prints '{ sub q { "o" }; multi g(Int) { q() }; multi g(Str) { q() ~ "s" }; { my sub q { "b" }; print g(1), g("") } }',
    'oos', 'a multi of a block';
prints 'my &c = { s(); my $a; my $was = $a; $a = 1; sub s { $a = 4; q() }; sub q { 1 }; { my sub q { 2 } }; $was }; print c(), c()',
    '44', 'with a variable of a closure';
prints q[EVAL 'sub q { "o" }; my $c = { q() }; sub g { q() }; { my sub q { "b" }; print $c(), g(), q() }'], 'oob',
    'in an EVAL';

prints 'class M { sub q { "o" }; my $c = { q() }; { my sub q { "b" }; print $c(), q() } }', 'ob', 'a closure of a class body';
prints 'class M { sub q { "o" }; sub g { q() }; { my sub q { "b" }; print g(), q() } }', 'ob', 'a sub of a class body';

prints '{ sub q($) { "o" }; class C { sub q($) { "c" }; has $.x = q(1) }; print C.new.x, q(1) }', 'co', "an attribute's default reads the class's own";
prints 'sub postfix:<!>($n) { "o$n" }; print EVAL("3!"); { sub postfix:<!>($n) { "b$n" }; print EVAL("4!"), &postfix:<!>(5) }; print EVAL("6!")',
    'o3b4b5o6', 'an EVAL of an operator leaves no binding behind';
