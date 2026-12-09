# A quant hash keeps alike-rendering elements apart in `.Str` and `.gist`

`bag(E.new, E.new).Str`, where `E` declares its own `gist`, rendered the two
elements as one weighted entry (`e(2)`); Rakudo renders `e e`. The quant hash
was rebuilt around the strings its elements answered, which merged them. The
`Str`/`gist` layout of a quant hash now has one implementation that takes each
element's text from its caller, the interpreter's renders object elements
through their own methods, and the by-name dispatcher arm that did this is
replaced by interpreter rows on the six quant hash types (ADR-11276 §9.248).
