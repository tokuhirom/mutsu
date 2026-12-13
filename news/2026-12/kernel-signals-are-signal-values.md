# `$*KERNEL.signals` holds `Signal` values

`$*KERNEL.signals` now lists the `Signal` enum values indexed by signal number, with `Any` in slot 0,
as rakudo does, instead of the signal names as strings (#21867). Code that filters it with
`~~ Signal`, such as Linux::Process::SignalInfo, now sees the signals.
