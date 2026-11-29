# A Pair-free construction attempt asks the class before reading values

A `CallMethodMut` site whose `.new` arguments are all out-of-band tries the
construction lane's Pair-free entry first (#19568). When some of the values
are variables, that attempt read each variable's current value and ran the
lazy route's class gate before `try_ctor_lane_kv` found that the
construction kernel refuses the class -- on every call, for a class the
kernel will never take. YAMLish's `Quoted` (roles, `Str:D ... is required`
attributes; the #19399 reproducer) paid ~2k instructions per construction for
that.

`try_ctor_lane_kv` is now two halves: `ctor_lane_kv_class` answers the
class-level questions (the early form's guards, the lane hit, the class's own
default constructor, no BUILD/TWEAK, the kernel's memoized class verdict) and
returns the lane's plan; `try_ctor_lane_kv_with` checks the values and
constructs. The variable-value attempt asks the class half first, so a
refused class costs no value reads, and passes the plan on, so nothing is
asked twice.

Callgrind, profiling build, against `main` at 76b1fc9b: the #19399
reproducer's `Quoted.new(:value("v$_"), :$tag, :$anchor, :type("'"))`
went from 24.59k to 22.54k instructions per call (-8.3%; slope of 1,000 and
3,000 calls). `method-call` +0.5% and `bench-class` +0.4%, the class half's
extra memo reads on calls the lane answers.
