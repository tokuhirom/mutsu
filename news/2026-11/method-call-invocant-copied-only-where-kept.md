# A planned method call copies its invocant only where it is kept

A planned method call (`run_method_call_plan`) copied the receiver into every
record on the way down, and each copy is an atomic increment and, at the end
of the call, an atomic decrement plus the cycle collector's survivor-drop
check:

- `push_method_dispatch_frame` took an owned invocant and cloned it again for
  the samewith context, even in a program that names no deferral builtin and
  no `samewith`, where neither record is built and both copies were dropped
  at once. It now borrows the invocant (`push_method_dispatch_frame_sym_ref`)
  and clones it only into the records it actually builds;
- the plan handed the frame a fresh clone of the receiver although the call
  was its last use; it now moves it;
- the slot frame made a copy of the invocant only to clone it into the `self`
  slot; it now borrows it.

A zero-work method call `$d.m()`: 5,983 → 5,359 instructions (-10%); `$d.bark()`
6,446 → 5,872; `benchmarks/bench-class.raku` 1,175.2M → 1,141.2M (-2.9%;
profiling build, callgrind, same main).
