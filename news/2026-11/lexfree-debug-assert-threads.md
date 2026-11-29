# The `GetLexFree` debug check no longer trips on a concurrent writer

Debug builds compare the first slot read of a sub's free variable against a
by-name read of the same name. The two reads are not atomic together, so when
another thread replaced the variable between them (a cache refreshed under a
`Lock`), the check fired although both reads were right:
`t/concurrency/thread-lock/thread-type-cache-absent-stress.t` failed about two
runs in eight on a debug build. The check now runs only while no other thread
can be mutating shared state. Release builds were never affected.
