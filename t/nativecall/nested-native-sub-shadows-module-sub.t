use v6;
use lib $?FILE.IO.parent(2).add('lib-nested-native-sub-shadows').Str;
use Test;
use NativeCall;
use NestedNativeShadow;

plan 2;

# A routine's `my sub ... is native` stays native on every call when the
# module also declares a `my sub` of the same name at its top level: its
# BEGIN-time trait binds the body to the native call, and each entry to the
# routine runs the trait for its own fresh routine (#22290 follow-up).
my $src = CArray[uint8].new(1, 2, 3);
is copy-out(nativecast(Pointer, $src), :elems(3)).list, (1, 2, 3), 'first call copies through the native routine';
is copy-out(nativecast(Pointer, $src), :elems(2)).list, (1, 2), 'second call does too';
