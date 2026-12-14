# callsame into a parent method enters the parent's planned frame

A `callsame`/`nextsame`/`callwith`/`nextwith` that advanced to the next
candidate ran it through `call_compiled_method`, which re-asked the whole
fast-path gate and built the frame from scratch on every call. The deferred
call now decides a method-call plan once per receiver class, candidate and
argument types (until the next type change), and replays it: the plan's
per-call checks, then the slot, lean or fast-binder frame it chose
(ADR-12875 D4). The plan is keyed on the candidate, so the common case of a
child's `callsame` into its parent's method is covered.

Per call (callgrind, release): a `callsame` into the parent class's method
26.6k to 21.1k instructions, `nextsame` 43.0k to 37.5k, `callsame` with one
argument 31.7k to 30.5k.
