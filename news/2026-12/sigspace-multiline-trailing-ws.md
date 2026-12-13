# A multi-line `:s` pattern keeps its trailing `<.ws>`

Under `:s`, the whitespace before a pattern's closing delimiter is significant
and ends the pattern in `<.ws>`, also when it holds a newline. mutsu dropped it
for a multi-line pattern, so a final `%`/`%%` separator lost the `<.ws>` after
it: RDF::Turtle's `regex predicateObjectList { :s ... %% ';' }` stopped after the
first item whenever a space followed the `;`.
