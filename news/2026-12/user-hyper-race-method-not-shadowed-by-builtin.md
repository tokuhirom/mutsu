# A class's own `hyper` / `race` method wins over the built-in wrap

`.hyper(...)` and `.race(...)` with arguments were intercepted in the VM's
method-call ops and turned into a configured `HyperSeq` / `RaceSeq` for every
receiver, before the shadow query's answer was consulted. A class declaring its
own `method hyper(\iterable, ...)` therefore never ran it once it passed an
argument: `Q.hyper(1)` returned an empty `HyperSeq`.

ParaSeq's `hyperize` calls exactly such a method (`ParaSeq.hyper(iterable, ...)`),
so the whole distribution (48 test files) regressed. The intercept now answers
only when no user declaration shadows the built-in method (#21422).
