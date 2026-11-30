# ADR-19700: Select PGO training tests by a stable path hash

- **Status**: Accepted (issue #19700, 2026-11-30; supersedes the training corpus selection in ADR-19644)

## Context

ADR-19644 chose every eighth path in the sorted `t/**/*.t` list for PGO
training. Adding one test shifts the position of every later path. Two
adjacent main commits that each added a test changed about 1,362 of the 1,483
selected files, and deterministic benchmark rows moved by 3–12% on workloads
the commits did not touch. The selection method made an unrelated test addition
change the optimizer's input across most of the interpreter.

## Decision

Select a tracked test when the first 64 bits of SHA-256 of its repository path,
interpreted as a big-endian unsigned integer, are divisible by `PGO_SAMPLE`
(default 8). Read tracked paths from Git with NUL separators. A path's decision
is independent of its position in the tree, so adding a test cannot change the
selection of any existing test. `PGO_SAMPLE` must be positive.

Keep ADR-19644's other decisions: the instrumented and optimized builds, the
60-second limit per training file, the held-out benchmarks, cross-target plain
builds, and the macOS verification condition.

## Consequences

The first build with this corpus will change its profile and may step the
deterministic series once. Later test additions change the profile only when
the new path itself is selected. Corpus order and parallel training timing can
still affect the profile; assess those sources after the selection is stable.

## Alternatives

- A checked-in file list would remain stable but require manual updates as
  test coverage changes.
- Selecting by a checksum such as `cksum` would be stable too, but SHA-256 in
  Python's standard library makes the path-to-sample rule explicit and easy to
  test on every CI host.
