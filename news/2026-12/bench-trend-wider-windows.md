# The benchmark trend page shows wider commit windows

The commit-window buttons on the benchmark trend page used to offer 50, 150 and all commits, with
150 as the default. The deterministic series now records thousands of commits, so 150 commits
covered only a few days, and the trends worth reading take longer than that. The buttons now offer
300 (the new default), 1000 and all. An old link that asks for `window=50` or `window=150` opens
at the default instead of failing, as other retired URL values already did.
