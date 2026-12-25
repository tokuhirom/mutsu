use v6.e.PREVIEW;
use Test;

# From 6.e on `.parse` leaves the caller's `$/` alone, also when it fails in a
# closure (#24249).

plan 6;

grammar G { token TOP { . } }

my &parse = -> $s { $/ = 42; my $m = G.parse($s); $/ };
is parse('a'), 42, 'a parse that succeeds';
is parse('abc'), 42, 'a parse that fails';
is parse('abc'), 42, 'the second time too';

my &subparse = -> $s { "x" ~~ /x/; my $m = G.subparse($s); ~$/ };
is subparse('abc'), 'x', 'a subparse that succeeds';
is subparse(''), 'x', 'a subparse that fails';

sub in-routine($s) { $/ = 42; my $m = G.parse($s); $/ }
is in-routine('abc'), 42, 'in a routine';
