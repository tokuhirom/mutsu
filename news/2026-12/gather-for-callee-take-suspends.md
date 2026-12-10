# A `gather for` with its `take` in a called routine stays lazy

`gather for 1..* -> $a { helper($a) }`, where `helper` does the `take`, hung:
a take inside a nested routine call cannot suspend the lazy pull at the take
itself, so it only parks a deferred suspension, and until now only
condition-driven loops (`loop`, `while`) consumed it at their iteration
boundary. A `for` loop now consumes it too, once the iteration's body has
completed (after its rw write-back), and resumes at the next element.

This unblocks List::Utils' `sliding-window` and `sliding-window-wrapped`,
whose takes live in a helper sub (#20844).
