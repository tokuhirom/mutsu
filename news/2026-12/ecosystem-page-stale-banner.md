# The ecosystem page warns when its numbers are stale

From 2026-12-06 to 12-12 every scheduled ecosystem sweep failed. During that time the ecosystem
page kept showing the 12-06 parity figures. Nothing on it said they were six days old, and fixes
merged since then were not reflected.

The page now checks the age of the ledger's newest measurement. When it is more than two days old,
the page shows a warning banner above the numbers. The banner gives the age in days, explains that
recent sweep runs have not landed, and links to the sweep's workflow runs. The sweep is scheduled
about twice a day, so two days without a measurement means something is wrong. The site's e2e test
checks that the banner shows exactly when the ledger is more than two days old.
