# Cheaper `.clone`, and type checks of type objects are remembered

`$obj.clone` on a plain object asked the built-in rows of every ancestor before
it copied the attributes; it is answered first now. Whether a type object
matches a type (`my P @a = P xx 3` checks every element) is remembered per pair
of types, as it already was for instances.
