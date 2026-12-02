# A `start` task parked on an unreachable promise is collected

Since ADR-17790 stage 1, an `await` in a `start` body parks the task on the
awaited promise's subscriber list. The parked task owns its frame, so a promise
that only that frame references formed a cycle the cycle collector could not
see. The task, its interpreter and everything the frame held stayed alive
until exit. A loop of `start { my $p = Promise.new; await $p }` grew without
bound: about 130 MB per thousand tasks holding a 100 KB buffer each. On rakudo
the same loop levels off.

A parked task is now a traced subscriber. It reports to the collector the
handles its parked frames own outright: their local slots, their saved operand
stacks, and its block. A handle the task might share, such as its interpreter
or a frame's env, is left out, so the worst case is a leak rather than an
early free. The collector reclaims the promise and the task together. It
drops the task once the stop-the-world has ended, and the frame's `LEAVE`
phasers do not run, as on rakudo. A task whose promise is still reachable
from outside is untouched and resumes as before. #19819.
