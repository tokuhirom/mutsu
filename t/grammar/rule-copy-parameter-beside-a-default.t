use Test;

plan 8;

my @seen;

grammar A {
    token TOP { <a(3)> }
    token a($n is copy, $m = 7) { x { $n = 9; @seen.push($n, $m) } }
}
ok A.parse('x'), 'a rule assigns to an is copy parameter ahead of a default';
is-deeply @seen, [9, 7], '... and reads both';

@seen = ();
grammar B {
    token TOP { <b(3)> <b(3, 1)> }
    token b(Int $n is copy, Int $m = $n + 1, Str $s = 'q') { x { $n += $m; @seen.push($n, $s) } }
}
ok B.parse('xx'), 'typed parameters, and a default that reads the first one';
is-deeply @seen, [7, 'q', 4, 'q'], '... for each call';

@seen = ();
my $z = 1;
grammar C {
    token TOP { <c($z)> { @seen.push($z) } }
    token c($n is rw, $m = 7) { x { $n = $m } }
}
ok C.parse('x'), 'an is rw parameter ahead of a default';
is-deeply @seen, [7], '... writes the variable of the caller';

@seen = ();
my token d($n is copy, $m = 7) { x { $n = $m + 1; @seen.push($n) } }
ok 'x' ~~ /<d(3)>/, 'a lexical token';
is-deeply @seen, [8], '... does the same';
