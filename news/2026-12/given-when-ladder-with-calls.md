# A `given`/`when` ladder whose clauses call routines also runs as jumps

ADR-22515 D4. A ladder now flattens when its clause bodies call user code or its matchers are
not literals (`when Int`, `when * > 1`, `when m($_)`), as long as each passes the slot-closed
scan. A routine called from a clause can still `succeed` the `given` or `proceed` to the next
clause: the ladder's entry carries a small table of its clauses, and the interpreter loop that
runs the ladder resumes there when such a signal reaches it. The table is read only when a
signal arrives. Such a ladder stays interpreted; a call-free literal ladder still runs natively.

A loop of 300k iterations over a three-clause ladder with a call in one clause went from about
185 ms to about 150 ms. `MUTSU_GIVEN_FLATTEN=off` keeps every ladder on the compound `Given`.
