# The ecosystem sweeps survive one unreachable apt repository

The scheduled ecosystem sweep of 2026-12-14 lost its whole F shard because
`packages.microsoft.com` answered 403 during `apt-get update`, which then
exited 100 before bubblewrap was installed. Both the regular sweep and the
REA-only sweep now retry `apt-get update` three times and then carry on with
the package lists that did refresh; bubblewrap comes from the Ubuntu archive,
so a third-party repository outage no longer costs a shard. A real archive
outage still fails at `apt-get install`, and the bwrap probe still refuses to
measure unsandboxed.
