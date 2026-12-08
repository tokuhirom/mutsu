# A block-first listop's trailing comma ends at `)` and `]`

`(map { $_ * 2 }, 1, 2, )` and Data::Selector's
`join( ',', map { ... }, 1 .. 20, )` failed to parse: after a block argument,
the listop's argument loop accepted a trailing comma only before `;`, `}` or
the end of input. A trailing comma now ends the list before `)` and `]` too,
as it already did right after the block (#20548).
