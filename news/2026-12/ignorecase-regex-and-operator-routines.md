# Case-insensitive regexes and assignment operator routines

A regex with `:i` no longer folds the text that it matches against, only the
comparison of a literal. `"ß" ~~ /:i ^ \w $/` matches, `"ı"` is no longer an
`i`, and the match text and `.subst` work on the characters of the subject.

`&[mod=]`, `&[x=]`, `&[**=]`, `&[(|)=]` and the other assignment forms of the
core operators are now routines that assign, also under the name
`infix:<mod=>`. `eq=`, `leg=` and the other comparison operators are refused,
as in Rakudo.

Smaller fixes:

- `<.at($n)>`, `<!at($n - 1)>` and the other spellings of `<at(...)>` take an
  expression, and a character class may hold comments between its parts.
- Subscript adverbs that do not go together (`%h<a>:k:v`) give a `Failure`.
- `-«$list` gives a list, not an itemized one.
- `852↉` is 852, and a numeral such as `༯` is not a postfix.
- `IO::Path::Win32.absolute($base)` takes the volume of `$base` for a path that
  has none.
