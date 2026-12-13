# A compound class name's intermediate package can be named, inside an outer package when the head is one

After `class Foo::Mine::Boom { }`, the intermediate `Foo::Mine` now resolves as
a package term whose stash lists `Boom`, as on rakudo, instead of dying with
"Could not find symbol '&Mine'". Inside a module, a compound name whose head
names a package that exists outside it, such as `class X::Imported::Boom` in
`unit module M` (`X` being CORE's exception package), is installed into that
outer package the way rakudo does: the importer can write `X::Imported`, its
stash holds `Boom`, and the class keeps its composed name
`M::X::Imported::Boom` (#21572).
