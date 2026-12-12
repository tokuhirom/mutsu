# A class can inherit from the IO::Path SPEC variants

`class PW is IO::Path::Win32 { }` died with "'PW' cannot inherit from 'IO::Path::Win32' because
it is unknown", and the same happened for `IO::Path::Unix`, `::Cygwin` and `::QNX` (#21196). mutsu
knew the variants as types, but they were missing from the builtin types an `is` parent may name.

They are now inheritable, and a subclass takes its variant's SPEC (the nearest variant in its
MRO decides), as the variant itself does: `PQ.new("x").SPEC` is `IO::Spec::QNX` for
`class PQ is IO::Path::QNX`, and `.raku` omits the SPEC the class implies, as on rakudo.
