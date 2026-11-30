# PGO training no longer reshuffles when a test is added

The PGO build used every eighth path in the sorted test list. Adding one test
changed the position of every later path, replacing most of the training
corpus and moving unrelated deterministic benchmark rows by several percent.

Training tests are now selected by a stable hash of their repository path.
Adding a test can add that one file to the corpus, but cannot change whether
any existing test is selected. A self-test in `make checks` pins the rule.

Fixes #19700.
