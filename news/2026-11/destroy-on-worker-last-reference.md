# A DESTROY whose last reference dies on a worker runs

An instance's `DESTROY` is queued on the thread that drops its last
reference, and that thread's interpreter runs it at its next drain point. A
worker can drop the last reference after its body has finished: its
interpreter's frames on the way out, or a `start` promise's handles at the task
boundary, after the awaiter has already let go of the result. No interpreter
was left to run that queue, and the task boundary threw it away, so a `Thread`
or `start` body's instances could silently skip their `DESTROY` (always, for
instances that died with the body; now and then, one whole `start` batch, for
results the awaiter dropped — #19546).

Those leftovers now move to a process-global queue that the next drain point of
any interpreter runs. The worker drops its interpreter before keeping the
promise and its rejecter before the task runs, and
`$*VM.request-garbage-collection` waits for the teardowns of pool tasks that
had already finished, so what they released has died before the collection.

Pinned by `t/vm/destroy-worker-last-reference.t`;
`t/oo/construct/destroy-decided-at-construction.t` passes 40 concurrent runs
out of 40 on a release build.
