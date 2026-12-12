# A CArray of CStruct objects iterates its structs

`CArray[P].iterator` and `$c».method` over a CArray of CStruct objects
handed out the raw struct pointers as `Int`s, because once a `CArray[T]`
became an instance of its composed class, neither path saw it as the
buffer-backed positional it is. `.iterator` now follows rakudo's
`Any.iterator` (`self.list.iterator`) for any receiver that declares its own
`list`, and a hyper method call reads a CArray instance's `.list`.
CSS::Properties' README sample (`$css.properties(:all)`) runs again (#21447).
