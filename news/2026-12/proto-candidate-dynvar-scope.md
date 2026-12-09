# A proto candidate's `:my $*x` stays in that candidate

A `:my $*x = …;` declared in one candidate of a proto token
(`token statement:sym<for> { … :my $*in-loop = True; … }`) used to run whenever
**any** candidate of the proto was entered. The grammar's declaration table was
keyed by the bare rule name, so all of a proto's candidates shared one entry,
and the proto call entered it before any candidate was chosen. A sibling
candidate (`statement:sym<next>`), its code blocks and its action then saw the
value.

The table is now keyed by the candidate's full name (`statement:sym<for>`,
however the adverb is spelled). A proto call enters only the proto body's own
declarations, and each candidate enters its own when it is tried. This covers
the compiled regex VM, where a candidate gets its own binding window and
backtracking to the next candidate removes it, as well as the eager/LR path,
the no-capture matcher, a proto start rule and the reduce walk. This matches
rakudo.

Alma's parse-time `next`/`last` outside a loop check depends on this
(`$*in-loop`), and its `t/features/for-loop.t` and
`t/integration/corner-cases.t` now pass (#20742).
