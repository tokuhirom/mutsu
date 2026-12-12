# Custom IO::Handle protocol calls run through the compiled resolver

A class `is IO::Handle` that implements `WRITE`, `READ` and `EOF` gets the high-level methods
(`print`, `say`, `get`, `lines`, `eof`, `words`, ...) because the VM routes them through those
overrides. Those protocol calls, and the Str method (`words`/`split`/`comb`) that receives the
text read from such a handle, used to go by name through the runtime dispatcher. They now
dispatch through the compiled method resolver, so inherited and multi protocol methods run as
compiled bytecode through the method caches. The slow-path ratchet drops by five. Part of
#20195.
