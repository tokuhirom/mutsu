# Precomp verification ignores BEGIN-filled parameter chunks

With `MUTSU_PRECOMP_VERIFY=1`, a warm run of a file that uses a slang calling
`DEPARSE` at BEGIN time reported a mismatch between the cached and the freshly
compiled unit (#22186). The injected RakuAST::Deparse prelude class gets its
parameter code slots filled while BEGIN runs, before the cache entry is
written, while a fresh compile leaves them empty. The verifier now compares
both encodings without those lazily filled parameter chunks.
