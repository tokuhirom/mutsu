# A core type's name ahead of a class that takes it over stays the core type

In `{ sub e(Range $a) { 1 }; my class Range { }; e(Range.new) }` the parameter
accepted the class declared after it. A type name now means what the scope
holds where it is written, as in rakudo: in signatures, attributes, `~~`,
`when` and method calls on the type, and also in a package that declares such a
class further on, which used to die with `Invalid typename 'M::Range'`
([#24407](https://github.com/tokuhirom/mutsu/issues/24407)).
