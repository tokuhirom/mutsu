# Debug builds no longer die on a reused nested `.map` closure

A debug build checks every reused capture-shape map plan (ADR-22833) against
a fresh build. The check compared the plans' captures in order, but a plan
lists them in its env's iteration order, which two closures of one shape need
not share. A nested `.map` closure run again on a later loop iteration then
died with "a capture-shape plan disagrees with a fresh build" (main's
`debug-tap` CI job, #22931). The check now compares the captures as a set.
Release builds were not affected.
