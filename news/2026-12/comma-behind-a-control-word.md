# `last , 3` is refused

`last`, `next`, `redo`, `proceed`, `succeed` and imported routines take
arguments, so a comma that white space separates from them stands where a term is
expected: "Preceding context expects a term, but found infix , instead". mutsu
ran the word and dropped the list. `last, 3` is a list, as before.

A `/` or `^^` behind an unknown name is read as the start of its argument, as in
rakudo: `nosuch / 3` reports the regex that is not terminated.
