# `tr///` maps characters as `.trans` does

`tr/a..e/xy/` repeated the last replacement (`yxyyyyy`), where `.trans("a..e" =>
"xy")` starts again from the first. Both now run the same code:

- A short replacement list starts again; `"\r\n"` and a letter with marks are one
  character.
- With `:c` each stretch between the matches takes the replacement of the key
  before it, and a closure gets the match that ends the stretch.
- `"/a/"` as a key is three characters, not a regex.
- A range that runs backwards (`o..e`) is its last character.

Also:

- `@a»++` on elements made by `.item` set each of them to 1.
- `[\minmax] 2,` gives `(2..2,)`.
- `.uniprop("Titlecase_Mapping")` keeps the iota subscript of a Greek letter.
- `R.`, `R:=`, `X:=` and the like throw `X::Syntax::CannotMeta` with all its
  attributes.
