# The t/ wrappers start one shell per file

`scripts/run-t-test.sh` and `scripts/run-t-ast-eval.sh` ran every file through `scripts/flaky-retry.sh`,
a second bash that reads the quarantine ledger. Only a few of the 15,000+ files are listed there, so
the wrapper now looks for the path itself and starts the interpreter directly when the ledger does not
mention it. A `prove -j8` run over 986 files went from 10.9 s to 10.3 s.
