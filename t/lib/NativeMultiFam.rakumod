unit module NativeMultiFam;
use NativeCall;

proto sub nabs(|) is export {*}
multi sub nabs(int32 --> int32) is native is symbol('abs') { * }
multi sub nabs(Str $s) { "str $s" }

multi sub nlen(Str --> size_t) is native is symbol('strlen') is export { * }

multi sub plain-pair(Int $n) is export { "int $n" }
multi sub plain-pair(Str $s) is export { "str $s" }

sub native-abs(int32 --> int32) is native is symbol('abs') is export { * }

role Loud is export { method CALL-ME(|) { "loud" } }
sub other(Int $n) is export { "other $n" }
