# A C `free()` of a CStruct body no longer crashes mutsu

`free(nativecast(Pointer[void], $struct))` on a CStruct object built in Raku
aborted the process: mutsu allocates the body itself, so libc was handed a
block it never allocated. Such a call is now absorbed, and the object releases
its body when it dies (Proposed ADR-21683). This fixes NativeHelpers::iovec's
`t/01-basic.rakutest` (#21683).
