use v6;
use MONKEY-SEE-NO-EVAL;
use Test;

# `(my $x = ... MODIFIER)` read back from its RakuAST tree keeps the modifier.

plan 6;

sub run-ast(Str $code) { EVAL $code.AST }

is-deeply run-ast('my @r = (my $x = $_ for 1..3); @r.List'), (3, 3, 3), 'for';
is-deeply run-ast('my $i = 0; my $r = (my $x = $i while $i++ < 3); $r.List'), (1, 2, 3), 'while';
is-deeply run-ast('my $r = (my $x = $_ given 7); ($r, $x)'), (7, 7), 'given';
is-deeply run-ast('my $r = (my $x = 5 if 1); ($r, $x)'), (5, 5), 'if, true';
is-deeply run-ast('my @r = (my $x = 5 if 0); @r.elems'), 0, 'if, false';
is-deeply run-ast('my @r = (my $x = 5 unless 1); @r.elems'), 0, 'unless';
