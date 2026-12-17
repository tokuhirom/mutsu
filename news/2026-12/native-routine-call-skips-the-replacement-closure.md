# A call of an `is native` routine no longer interprets NativeCall's closure

Every `is native` routine's body is, after its first call, a `-> |c { ... }`
closure that upstream NativeCall binds: it checks the argument count, converts
callbacks, calls `nqp::nativecall`, and checks the return constraint.
Interpreting that closure cost about 120,000 instructions per call, against
about 13,000 for the native call itself.

When the routine's body is that closure, from the NativeCall source whose hash
mutsu pins, and the call is on its common path (the call site is built, no
named arguments, the count matches the signature, no callback parameters, no
return constraint), the VM now does what the closure does directly: it runs
the same `nqp::nativecall` with the routine's return type and arguments
(ADR-22471 D1). Every other case still runs the closure, so errors and
conversions are unchanged. `MUTSU_NATIVECALL_INTRINSICS=0` turns it off.

Measured with callgrind on a loop calling `double EuclideanDistance(CArray[num64],
CArray[num64], int32)`: 133,000 to 48,000 instructions per call.
