# The `working` label sync runs only on claim comments

`.github/workflows/claim-label.yml` used to start a job for every comment on
an issue: status notes, decision records and review replies included. None of
those can change the claim log, but with many agents working in parallel they
added up to about 380 runs a day. Each run queued for the same runners as CI,
which made the Actions backlog worse.

The job now starts only when a comment beginning with `Claiming:` or
`Releasing:` is posted, edited or deleted. For an edit, the check also looks at
the old body, so an edit that turns a claim into prose still removes the label.
Close and reopen events, the three-hourly scheduled reconcile and the stale-claim
expiry are unchanged.
