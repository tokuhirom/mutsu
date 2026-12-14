### `callframe(N).line` of a frame whose call was inlined

A routine running on the TRIR tier that inlined its call to another routine
made that callee's frame record the caller's stale line as its call site, so
`callframe(N).line` (and a backtrace) one frame out reported the line of the
frame further out. The inlined call now records its own line (#22111).
