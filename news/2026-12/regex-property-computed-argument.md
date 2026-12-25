# Property tests in a regex take any expression as their argument

`<:gc($category)>`, `<:Script("$name")>`, `<:Numeric_Value(* > 4)>` and
`<:gc(/^L/)>` now evaluate their argument while the regex matches; before, only
a literal argument could match. The category classes (`<:Lo>`, `<:Mn>`, `<:L>`)
now use the same Unicode 18 table as `.uniprop`
([#23725](https://github.com/tokuhirom/mutsu/issues/23725)).
