# Metamodel classes are named without the `Perl6::` prefix

`Foo.HOW.^name` answers `Metamodel::ClassHOW`, as Rakudo 2026.12 does; up to
2026.11 it was `Perl6::Metamodel::ClassHOW` (#23479). The same holds for every
metamodel class and metarole, for `.HOW.gist` / `.HOW.raku`, and for the error
messages that name one. The old name was never usable in source, in Rakudo or in
mutsu, and still is not.

mutsu kept the two spellings side by side: instances were made under the long
name, type objects under the short one, and comparisons, type checks and the
display translated between them. There is one name now, and that translation is
gone.
