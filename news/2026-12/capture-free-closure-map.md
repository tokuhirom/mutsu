# Capture-free closures skip the env snapshot and share one map plan

A closure literal whose body names nothing of its creator, such as `*.WHICH`, `* * 2` or
`-> $x { $x + 1 }`, is now built without snapshotting its creator's env: the snapshot could not
be observed. The body is recognized by a whitelist of ops that read no name
(`CompiledCode::capture_free_closure`). Every closure of such a body also shares one inline
`.map`/`.grep` plan, kept on the body's chunk, where a new plan used to be built for every
evaluation of the literal.

On a profiling build (callgrind slope per iteration), `@a.map(*.WHICH).join` over two elements
went from 49.6k to 42.6k instructions, and `@a.map(* * 2).sum` from 34.8k to 28.0k (#22833).
