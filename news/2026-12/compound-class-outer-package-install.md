# A compound class name creates its intermediate packages, inside an outer package when the head is one

`class Foo::Mine::Boom { }` now declares `Foo` and `Foo::Mine` as packages, so
`Foo::Mine` can be named as a term and `Foo::Mine.WHO.keys` lists `Boom`, as on
rakudo. Inside a module, a compound name whose head names a package that exists
outside it, such as `class X::Imported::Boom` in `unit module M` (`X` being
CORE's exception package), is installed into that outer package the way rakudo
does: the importer can write `X::Imported`, its stash holds `Boom`, and the
class keeps its composed name `M::X::Imported::Boom` (#21572).
