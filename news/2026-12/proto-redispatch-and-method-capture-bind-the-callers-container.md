# A proto's `{*}` and a method's `|c` bind the caller's container

ADR-19693 D1 says an rw-capable parameter binds the caller's container, and
that a redispatch keeps the containers. Two routes still went by name.

**A method's capture.** A `|c` capture (and a `*@a is raw` slurpy) promotes
the caller's slot to a cell through the call-frame record. It found that slot
through the argument's `VarRef` tag, which a method call's arguments do not
carry. So `D.k($v)` with `method k(|c)` fell back to the by-name route: it
installed a cell under the caller's name in the callee's env and queued an
exit writeback of `v`. The capture now also asks the call site's slot map
(`arg_source_slot`), as the general binder's positional route already did.
A cell promoted for a method argument registers the variable's type, so a
relayed write of a `Str` into `my Int $v` still dies with
`X::TypeCheck::Assignment`.

**A proto's `{*}`.** `{*}` redispatched with the proto's entry-time arguments
and the caller's variable names. That worked only while the proto's capture
put its cell under the caller's name, where the candidate's `is rw` bind found
it again by name. With the capture holding the caller's own cell, the
candidate's write landed in a fresh cell and was lost. `callsame` from a
method wrapper (`-> \SELF, |c { callsame }`) had the same shape. Pushing a
proto body's or a method wrapper chain's dispatch frame now leaves a one-shot
`capture_handoff` token, which the routine's own signature bind takes: the
cells its `|` capture bound replace the frame's arguments
(`hand_capture_containers`), so `{*}` and `callsame` pass the containers
themselves.

A `{*}`-only proto method used to clear `current_code` while its candidate
ran, so the candidate's call-frame record named no caller and its `is rw`
parameter took the by-name route too. The frame is now marked `bodyless`
instead, and the record names the real caller.

On the `t/` suite this removes every by-name writeback the RakuAST deparser's
`proto method deparse(|)` produced for plain caller variables.
