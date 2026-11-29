# NativeCall strings handed to C live in the C heap

Two kinds of string buffer pass from mutsu to a C library for good. One is an
`explicitly-manage`d string, which `nativecall.rakudoc` says "must be handled by
the C library itself". The other is a `Str` returned from a callback. In both
cases the C side may `free()` the buffer, as it can on Rakudo, where MoarVM
allocates them with the C `malloc`.

mutsu used to allocate them with Rust's global allocator. A C `free()` of such
a buffer was valid only because that allocator happened to be `System`, which
is glibc's `malloc`. Under any other global allocator glibc aborts the
process, and #19198 is measuring jemalloc: with it installed, freeing an
explicitly-managed string died with `munmap_chunk(): invalid pointer`.

Both buffers now come from `libc::malloc` (`cstr_repr::c_heap_string`), so a C
`free()` is valid whichever allocator serves Rust code.
`t/nativecall/nativecall-explicitly-manage-c-free.t` frees managed strings from
C and checks that the C heap is still usable afterwards.
