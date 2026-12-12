# Private method calls are answered from the method-call site cache

A private call (`self!m(...)`) carries the `!` modifier, which the
method-call site inline cache refused outright, and it never takes the early
plain-method lane, which serves bare names only. So every call of a private
method walked the opcode's whole probe stretch to the plain-method lane's late
gate, recomputed the lane key (one type key per argument) and probed two
tables before the planned call ran.

The late gate now records its plan for the call site, and a site entry may be
keyed on the `!`-prefixed name the plan already uses. This is as sound as a
public entry. A planned private call has one possible target per receiver
class: the plan table refuses a receiver MRO that declares two `!m`s. Every
replay re-asks the calling context's permission. No method kernel or JIT arm
runs a private plan.

An empty two-argument private call in a loop went from 1,265M to 879M
instructions per 100k calls (callgrind), and `self!ready(1, $f)` from
2.77 µs to 2.0 µs. Text::CSV's `parse` makes several private calls per field.
