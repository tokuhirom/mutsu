# A 6.c routine returns a Proxy without FETCHing it

Under `use v6.c`, a routine that is not `is rw` now hands a returned `Proxy`
back without FETCHing it, as rakudo's `nqp::p6decontrv_6c` does. The caller
can then bind and assign through it, while a returned `Scalar` is still
decontainerized. A routine compiled under 6.c records this on its compiled
form (`keeps_returned_proxy`), and every call path that FETCHes a returned
Proxy checks it. Proxy::Watched depends on this: its non-rw
`watch-var($monitor is rw)` candidate forwards the Proxy built by an inner
candidate, and the caller assigns through it. Its `t/01-basic.t` now gets from
14 to 33 of 46 tests (#21684). The next failure is filed as #21757.
