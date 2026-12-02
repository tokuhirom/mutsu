# The expression levels stop where no infix operator can start

After every operand, each precedence level from the tightest infix level up to
`or` used to skip whitespace and probe the text for its own operators. The
probes covered user-declared infixes (with a walk over the lexical scopes),
compound assignments, comparison and meta operators, and word operators. Most
operands end at `;`, `)`, `]`, `}`, a block's `{` or, inside an argument list,
a `,`, where every one of those probes failed.

Stage 1 of ADR-19807 adds the operator-position classifier as a negative
check (`src/parser/expr/op_class.rs`). `no_infix_at` answers from the first
byte whether any infix of any level can begin at the position, and
`no_tight_infix_at` also excludes `,` for the levels tighter than item
assignment. Each level loop whose probes would only have failed there now
stops at once. A user-declared infix that starts with one of those bytes
(`sub infix:<,,>`) turns the shortcut off.

The L10N keyword and infix guards are now inline and their vocabulary lookups
out of line. The unlocalized parse no longer depends on the codegen partition
for that one `Cell` read.

Parsing `benchmarks/bench-threads-serial.raku` drops from 2.43M to 2.20M
instructions (-9.3%) (#19807).
