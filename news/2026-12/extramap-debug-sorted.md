# Undeclared object attributes print in key order

An object's undeclared attributes (`AttrMap`'s `ExtraMap`) now print their
entries sorted by key in `Debug` output. The compiler's method byte-parity
test compared `Debug` dumps of two compilations whose constant pool held an
`X::Placeholder::Block`, and the hash order of its two attributes made the
test fail about half the time (#22869).
