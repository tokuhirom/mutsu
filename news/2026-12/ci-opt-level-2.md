# CI tests a binary built at opt-level 2

The `test-suites` job builds the release binary at `opt-level` 2 instead of 3:
599 instead of 729 seconds on a four-core machine, with the suites about as
fast. Published binaries and the tests in front of a release keep 3 (ADR-23780).
