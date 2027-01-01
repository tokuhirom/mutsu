# `@a.first($matcher) = 1` and `@a.AT-POS($i) = 1` write the element

An assignment through a built-in method took the variable that held the matcher
or the index for the value itself. `@a.first($f) = 1` and `%h<a>.first(&f) = 1`
were refused, and `@a.AT-POS($i) = 1` said that the index was out of range. Now
the arguments are read first, `:$end` and the other adverbs too.
