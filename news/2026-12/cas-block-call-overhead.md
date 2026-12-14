# `cas` with a block, and closures created per call, cost less

`cas $!head, -> $next { Node.new(:value($v), :$next) }` is how a lock-free
data structure such as Concurrent::Stack swaps its head. Each such `cas` paid
for work that never changes between calls (#11482):

- `cas` looked up its target and the topic in the frame by name, turning each
  name back into a symbol on every attempt.
- Calling the block checked a handful of internal markers (is it a wrapped
  token, a `.assuming` result, a composition?) by name, again converting each
  name every call.
- A block written inside a method is a new closure object each time the method
  runs. On its first call each one rebuilt the table of its parameter names,
  so a closure created per call rebuilt it every time. Closures created from
  the same place in the source with the same signature now share one table.

Measured on a release build (callgrind instructions), one push plus one pop of
a Concurrent::Stack-shaped stack costs 165.0k instructions, down from 171.6k.
