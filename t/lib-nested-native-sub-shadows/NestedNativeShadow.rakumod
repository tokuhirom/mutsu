unit module NestedNativeShadow;
use NativeCall;

constant libc = Str;

# A module-level `my sub` and a routine's own `my sub` share a name.
my sub memcpy(Pointer $dest, Pointer $src, size_t $size --> Pointer) is native(libc) {*}

sub copy-out(Pointer:D \ptr, Int :$elems!, Blob:U :$type = Buf) is export {
    my sub memcpy(Blob:D $dest, Pointer $src, size_t $size --> Pointer) is native(libc) {*}
    my $b = $type.allocate($elems);
    memcpy($b, ptr, $elems);
    $b
}
