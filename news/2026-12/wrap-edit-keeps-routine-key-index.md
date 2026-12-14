# Rebinding a routine's body no longer rescans every routine name

Editing a routine's wrap chain (`.wrap`, `.unwrap`, or binding `$!do`
through `nqp::bindattr`) dropped every routine-resolution memo, as it must,
and also the index that maps a routine's base name to its registry keys. The
next call by name then rebuilt that index by walking every routine the
program had registered. NativeCall binds `$!do` once per `is native`
routine, so loading a module with many native routines paid one walk of the
whole routine table per routine.

A chain edit changes no routine name, so it now keeps the index, as a wrap
made on another thread already did. A warm load of
`Gnome::Gtk3::ApplicationWindow` (1,105 `is native` routines) went from
16.84G to 16.03G instructions (-4.8%) on a release build, and a module with
400 native routines from 2.62G to 2.33G (-11%).
