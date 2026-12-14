# Calling a nextcallee callee enters the candidate's planned frame

The callable a method's `nextcallee` hands out ran its candidate as a generic
closure call: a fresh signature bind with the invocant as the first
parameter, and the method body run as a closure. Calling it now finds the
candidate's declaration again and replays the same plan a deferred
`callsame` uses (ADR-12875 D4): the plan's per-call checks, then the slot,
lean or fast-binder frame it chose. A candidate the plan cannot serve still
takes the closure call.

Per call (callgrind, release): Method::Protected's shape (a wrapper doing
`my &original = nextcallee; self.LOCK.protect: { original(self, |c) }`)
173k to 140k instructions (181k before ADR-12875's slices).
