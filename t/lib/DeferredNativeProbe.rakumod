# ADR-21203 amendment A2.3 / ADR-18012 S2b: `is native` declarations a warm
# load defers to their first use (see
# t/modules/compunit/deferred-native-registration-precomp.t).
unit module DeferredNativeProbe;
use NativeCall;
sub library is export { 'libc.so.6' }
sub strlen(Str --> size_t) is native(&library) is export { * }
sub abs(int32 --> int32) is native(&library) is export { * }
sub atoi(Str --> int32) is native is export { * }
sub labs(long --> long) is native('libc.so.6') is export { * }
sub uses-strlen(Str $s) is export { strlen($s) }
sub strlen-code is export { &strlen }
