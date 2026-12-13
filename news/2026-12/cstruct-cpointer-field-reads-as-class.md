# A CStruct field typed as a CPointer class reads back as that class

A CStruct attribute whose type is a class declared `is repr('CPointer')`
(`has Handle $.h`) read back as a plain `Pointer`, its type object `Pointer`
when NULL, so the class's own methods were gone (#21893). Rakudo hands back
the declared class, as a native call returning it does.

The field read now resolves a `CPointer` class the same way it resolves a
CStruct class. JsonC's hash walk (`$head.v.unmarshal` over `lh_entry`'s
`has JSON $.v`) works again.
