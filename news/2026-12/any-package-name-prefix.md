# `Any::Grepper` is a package name

A package name whose first component is one of the CORE term keywords
(`Any::Grepper`, `Nil::X`) failed with "Two terms in a row": the keyword
parser took `Any` as the whole term and left `::Grepper` over. A keyword
followed by `::` and a name is now left to the package-name parser (#20459).
Pod::Coverage::Full tests `$who ~~ Any::Grepper`, so Pod::Coverage and
Test::Coverage now load as on rakudo.
