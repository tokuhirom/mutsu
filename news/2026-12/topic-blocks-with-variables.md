# Blocks that read `$_` and declare variables cost less to call

Calling `{ my $y = $_ * 2; $y + 1 }` through a variable, or from `.max`,
`.min`, `.unique` and `.classify`, no longer builds a full call frame each time.
