# A loop kernel proves its `Str` buffer unique once per run

`Arc::get_mut` decides whether an in-place `~=` may grow the buffer where it
stands. It takes the weak count with a locked compare-exchange, and on a
one-byte append that single serializing instruction cost more than everything
else: about 1.1 ms of `string-concat`'s 1.5 ms section.

A loop kernel's append helper now asks it once per run. The helper records the
address of the body it proved unique in the run's loop context, and later
appends to the same body push without asking again. A poll, a new run, or the
copying path drops the proof. ADR-19681's amendment D6 (Proposed) gives the
soundness argument: between the proof and an append, nothing can create a
reference to the body. Debug builds assert the counts on every proven append.

The fastest local `string-concat@section` run went from 1.39 ms to 0.79 ms,
against rakupp v5.9.0's ~0.97 ms on the same container (#19681).
