# A deferral frame's candidates are shared, not copied, per call

Building the frame for `callsame`/`nextsame` (and the tail behind a wrapped
method) copied every remaining candidate's `MethodDef` out of the cached
deferral expansion, then dropped the copies when the call returned. Each
copy started with a cold frame plan and symbol memos, so a child method
calling into its parent rebuilt them on every call. The cached expansion now
holds each candidate as a shared declaration, and the frame takes a
reference to it (ADR-12875 D2).

Per call (callgrind, release): a `callsame` into the parent class's method
32.5k to 26.6k instructions (-18%; 34.7k before D2), `callwith` with one
argument 38.4k to 31.7k, `nextsame` 49.2k to 43.0k.
