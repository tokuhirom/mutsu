# A pull request spends fewer CI minutes

A pull request that does not touch the parser, the RakuAST layer or the compiler
now runs the `EVAL($ast)` ratchet on the test files it touches only, instead of
all 11,000, which took over three minutes. Runs on `main` and the release gate
still take the whole list. `scripts/ci-load.py` reports how long jobs wait for a
runner and what cancelled runs cost, and the ticket workflow asks for small
fixes to be put together (#23780).
