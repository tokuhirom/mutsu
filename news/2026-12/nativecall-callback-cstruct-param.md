# NativeCall callbacks take CStruct arguments and `our method`s

Three NativeCall fixes let Cairo's `Surface.Blob` write its PNG stream:

- A callback parameter declared as a `CStruct` class now gets the struct at the
  address C passed, as rakudo does, instead of a bare `Pointer`.
- `$!field = v` in a method of a struct cast from a pointer
  (`nativecast(Foo, $ptr)`) now writes the C memory. It used to change nothing.
- An `our method` taken as `&Class::name` can now run as a callback. Before,
  it died with "Code object has no compiled body".
