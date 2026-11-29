# The construction kernel reads each argument once

The construction kernel (ADR-19399) builds an object from a class's
per-key-set plan. It used to walk the named arguments twice: once to decide
that every value is one it may store (no Proxy, `Nil`, Seq or type mismatch),
and once to store them. Each walk decoded the argument's Pair, cloned its value
and decontainerized it again. The two walks are now one pass over the instance's
private copy of the template, which a refused argument drops before anything
else has seen it. A stored attribute also goes straight to the layout slot
recorded when the kernel was built, instead of looking its slot up per store.

callgrind, profiling build, per iteration: `Dog.new(name => ..., legs => ...,
breed => ...)` (bench-class's shape) 12.0k → 11.1k instructions (−7.5%),
`Point.new(x => $_, y => $_ * 2)` (method-call's) 12.4k → 12.1k (−2.8%), the
bench-ctor workload 107.9k → 105.3k (−2.4%).
