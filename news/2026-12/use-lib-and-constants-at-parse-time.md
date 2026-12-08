# `use lib` registers at parse time, and literal constants are in the unit pad

A top-level `use lib` of paths the parse folds (a literal, a
`$*PROGRAM.parent(N).add(...)` chain) is now registered in `$*REPO` when the
parser reaches it, as rakudo registers it at BEGIN time (ADR-20414 A2). The
parse already searched those paths for later `use`s. Now the running
interpreter's `$*REPO` matches too, so a parse-time `BEGIN` that reads
`$*REPO` after such a `use lib` no longer waits for the BEGIN-time prologue.
The unit's own run of the statement finds each spec registered and adds no
second copy.

A top-level term constant of a literal value (`constant PK = 3`) is in the
unit pad as well (B1). A parse-time `BEGIN` reads it directly, through a
routine it calls, or through an `EVAL`. The unit still declares the constant
itself.

```raku
use lib 't/lib';
BEGIN say $*REPO.repo-chain.head;   # .../t/lib, at parse time
constant C = 1;
BEGIN say C + 1;                    # 2, at parse time
```
