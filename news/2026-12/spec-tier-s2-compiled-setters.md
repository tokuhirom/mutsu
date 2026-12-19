# Specializing tier S2: settled setters run as compiled bodies

ADR-22739's first compiled bodies. Once a method's type feedback settles, a
planned call compiles the method into a short typed op list (`vm_spec_body.rs`)
for the call's argument kinds and runs it in Rust (`vm_spec_run.rs`) instead
of the method's frame. A body reads parameters, `self` and attributes, calls
accessors through the accessor lane, does built-in arithmetic and comparisons,
and buffers `$!attr = ...` stores, which it commits all at once when it
returns. Guards (argument kinds, plain payloads, the attribute layout) all
run before that commit, so a body that bails has changed nothing and the call
runs on its frame from the start.

A setter like `method setKey($k) { $!key = $k; self }` called in a loop went
from 10.0k to 3.3k instructions per call (callgrind, the loop's own cost
subtracted), the ADR's one-third target for straight-line methods. The trie
fixture's setters now take the compiled body. `MUTSU_SPEC_TIER=off` turns the
tier off.
