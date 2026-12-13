# `when X::Foo` on an exception from a module whose unit is named differently

A module file loaded as `Vikna::X` that declares `unit module Vikna` and then
`class X::Event::Stopped` installs the class into CORE's `X` package, as rakudo
does, so an importer writes it as `X::Event::Stopped`. The importer's parse
looked for such installs only under the name the module was loaded as
(`Vikna::X::`), missed them under the unit's own package (`Vikna::`), and
rejected `when X::Event::Stopped { ... }` with "needs parens to avoid gobbling
block". It now tries the declared unit package and a file's single top-level
package block too. Vikna's `Vikna::CommandHandling` parses again (#21896).
