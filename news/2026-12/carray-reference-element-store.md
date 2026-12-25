# Filling a CArray of strings costs less

A store into a `CArray` whose elements are references (`CArray[Str]`,
`CArray[Pointer]`, a nested `CArray`) looked the array's storage up once for
each of the three things it records about a slot. It now looks it up once.
`CArray[T].new` also remembers that the class runs NativeCall's own `new`
instead of checking it at every allocation.
