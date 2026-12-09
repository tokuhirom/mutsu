# A loop's `state` writeback skips the cell the store already holds

After every iteration of a loop, `sync_state_locals_in_range` writes the
body's `state` variables back to the state store. Since `StateVarInit` boxes
every state variable into a cell that the slot, the env and the store all
share, that writeback almost always handed the store the very cell it already
held. Each iteration still cloned the cell, released the old reference and
re-inserted it into the store's hash map.

The writeback now compares the authoritative copy (the slot, or the env for an
env-synced variable) with the stored binding first and returns before cloning
anything when they are the same. `sync_state_var` makes the same check for its
other callers. A store that holds a different value, such as a plain aggregate
written back before a cell existed, is still replaced.

On `roast/S04-declarations/state.t`'s hot line
(`sub foo () {$ = 42}; for ^N { $ = foo }`, whose loop body holds a bare
`$` of its own), callgrind, profiling build, second run after the build,
200k iterations: 2,224.7M -> 2,092.7M Ir (-5.9%). Refs #7573.
