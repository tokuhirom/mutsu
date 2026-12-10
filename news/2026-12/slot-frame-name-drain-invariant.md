# Debug builds assert that no by-name writeback drains in a slot frame

ADR-19693 D4 says a slot method frame (ADR-18393) never receives a by-name
`is rw` writeback: its body reads and writes no name, so nothing it runs can
produce a `ByName` source. Debug builds now check this. Both by-name drains of
the pending rw writeback list (`apply_pending_rw_writeback` and
`reconcile_caller_after_internal_dispatch`) assert that the running frame is not
a slot frame whenever they have a source to drain.

A slot frame reaches user code in only one way: an arithmetic op whose operand
type has a user operator candidate. A new test runs slot methods whose `+`,
`*` and `-` dispatch to user candidates. Those candidates make rw calls and
write a variable they close over, and the test pins that all of it drains in
the candidate's own frame. This guard comes before ADR-19693 stage 6, which
admits calls into slot frames.
