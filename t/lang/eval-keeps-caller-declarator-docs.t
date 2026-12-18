use Test;
use MONKEY-SEE-NO-EVAL;

plan 5;

# A string EVAL swaps the declarator-doc table for its own and puts the
# caller's back when it ends (#22586).

#| outer doc
sub documented() { 1 }

is &documented.WHY.Str, 'outer doc', 'the caller doc before any EVAL';
is EVAL('1 + 2'), 3, 'an EVAL without docs runs';
is &documented.WHY.Str, 'outer doc', 'the caller doc survives an EVAL without docs';

my &inner = EVAL(q:to/END/);
#| inner doc
sub inner() { 2 }
&inner
END
is &inner.WHY.Str, 'inner doc', 'a routine the EVAL returned keeps its doc';
is &documented.WHY.Str, 'outer doc', 'the caller doc survives an EVAL with docs';
