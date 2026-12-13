# `$*KERNEL ~~ /linux/` matches

A `Systemic` object such as `$*KERNEL`, `$*DISTRO` or `$*VM` used as a regex
subject was not matched as its name, so `given $*KERNEL { when /linux/ { ... } }`
never fired and `$*KERNEL.match(/./)` saw `K`. A regex match now reads its
`.Str`, as the `~~ 'linux'` form already did.

System::Stats::MEMUsage picks its platform this way, so every test died; it
now passes (#21644).
