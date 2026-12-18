# An EVAL of a plain expression skips the steps that handle declarations

A string `EVAL` whose code is only literals, operators and calls with such arguments
(`EVAL "3e0-4e0/5e0**6e0+7!"`) declares nothing. It no longer runs the steps that exist for
declarations: the BEGIN-prologue lifts and phaser reordering, the snapshot of the caller's
lexicals that catches a leaked `my`, and the CHECK-time scans of declarations, variables and
type names. Its calls are still checked (undeclared routines, argument types), and debug builds
run the skipped steps too and assert that they agree (ADR-22586 D5). The arithmetic `EVAL` of
#22586 went from 535k to 487k instructions per call.
