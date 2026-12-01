# A hot int-range `for` loop runs natively from iteration to iteration

An int-range `for` loop whose body ran as JIT code still left native code after
every iteration: the driver (`exec_for_loop_int_range`) looked the body's entry up,
took the entry poll, called it and mapped its status, and then did its own
per-iteration bookkeeping before the next call. That cost about 200 instructions
per iteration on top of the body.

A loop whose parameter lives only in its slot (`ForLoopSpec::param_slot_only`) and
needs nothing else per iteration now compiles a *driver body* instead of the plain
body, at the same threshold (`src/vm/vm_jit_loop_driver.rs`). It is the body's native
code with the loop around it. At the back-edge, a helper ends the iteration and binds
the next item, and the native back-edge poll follows. Anything that leaves the body
other than falling off its end — `next`, `last`, an exception, a `take`, a warning,
a halt — returns to the driver with the current item, and the driver handles it as
before. A pending loop-kernel retry (ADR-19288) still happens: the driver body
stops just before it.

Two smaller changes ride along:

- Loops that keep the per-iteration path look their body's entry up once per loop
  (`src/vm/vm_loop_body_entry.rs`).
- Storing a plain object into a `$` container no longer probes its attribute map
  for an Array/Hash subclass's backing store. The class layout records whether it
  has one.

bench-class, per warm workload (callgrind): 97.18M → 94.51M instructions (−2.75%).
A single cold run went from 131.71M to 129.81M.
