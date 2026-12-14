# A CArray or CStruct Str store allocates its C string once

Storing a `Str` into a `CArray[Str]` element or a `CStruct` `Str` field
copies the string's bytes into a NUL-terminated buffer that the C side
points at. Both sites copied the bytes and then pushed the NUL, so every
store reallocated the fresh copy. They now share
`cstr_repr::nul_terminated_byte_block`, which allocates the final size up
front.

`carray_ref_bind` drops from 2,390 to 2,001 instructions per `CArray[Str]`
store (−16%), about −1.5% of the whole store, measured with callgrind on a
warm precomp cache. Part of #21074.
