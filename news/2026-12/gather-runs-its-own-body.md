# The body of a `gather` is compiled once

A `gather` body used to be compiled a second time when the `gather` ran, apart
from the scopes around it. Now the closure compiled with the rest of the program
runs. A `LEAVE`, `KEEP` or `UNDO` phaser written in the body runs when the body
ends, as in Rakudo; it was skipped before.
