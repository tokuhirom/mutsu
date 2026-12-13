# A CArray's storage has MoarVM's zeroed slack

A native-backed `CArray[T]` handed to C now has zeroed spare room past its last
element, at least four elements' worth, as MoarVM's storage has. Net::ZMQ passes
a one-element `CArray[int32]` where libzmq expects a `size_t *`, so libzmq read
four bytes past the array; those bytes were leftover allocator memory, libzmq took
a huge option length from them, and `getsockopt` crashed with SIGSEGV. Net::ZMQ's
tests now pass.
