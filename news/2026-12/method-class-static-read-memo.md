# A method's read of a class-body `my` static skips the module stores

A method reading its class's `my` static (`class C { my $base; method m { $base } }`) compiles the
read to `GetUpvalue`, which falls back to the by-name chain. The chain first asks every module
store that could own the name (the compunit's file-scope lexicals, the package's `our`
variables, a unit module's imported lexicals) before it reaches the method frame's env, where the
call entry injected the class's statics.

The read memo of #18274 now also records that such a site answers from the env. Which store
answers depends on the site, not on the call, so the entry serves every later call of the method:
later reads skip the module stores and read the env binding directly. The binding is read live,
so a write or a rebind of the static is seen. The probes that depend on the running frame (a
nested sub's alias, an imported lexical, an `our` of the package) are still asked on each read,
and the entry is dropped when the module stores change.

A method call that reads one class-body static went from 11,690 to 11,174 instructions
(-4.4%, profiling build, callgrind slope); the read itself went from about 980 to about 540.
