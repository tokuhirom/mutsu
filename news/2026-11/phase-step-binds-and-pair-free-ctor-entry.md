# Cheaper construction phase steps, and a Pair-free construction entry

An empty `submethod TWEAK(:$!spec) { }` binds its attributive parameters
without a frame (#19437), but it still ran the method fast-path gate on every
construction. A bind-only step whose signature also has a lean-frame plan now
asks that plan's four per-call questions instead (`vm_phase_step_lean`'s
replay of the gate's verdict; debug builds assert the two agree), and the
fast binders' shared named-parameter arm reads an attributive parameter's
interned base name from the method definition instead of interning it per
call.

The construction kernel (ADR-19399) now takes its named arguments either as
the call's Pairs or as parallel key and value slices, and
`try_ctor_lane_kv` constructs a plain class from the latter under the ctor
lane's memo and guards, without a Pair ever being built. It is the entry the
out-of-band named-argument call sites and the JIT's known-class `new` call
(#19399).
