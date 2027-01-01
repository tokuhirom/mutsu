# A block of `.classify` or `.min` that stores into the element

`my %c = @a.classify({ $_++ }); %c{3}[0] = 77` no longer writes into `@a`: the
lists that `.classify` and `.categorize` build have containers of their own.

`.min`, `.max` and `.minmax` take the first defined value as the start of the
comparison, so a block that stores (`@a.min({ $_++ })`) leaves that one element
alone. This now holds for an Array that begins with missing elements, and for
`@a.reverse`, `@a.Seq` and `@a.values` as well.
