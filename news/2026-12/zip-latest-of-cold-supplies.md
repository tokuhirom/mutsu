# `zip-latest` runs a cold source to its end first

`Supply.zip-latest` paired the values of sources that are there at once by their
position, like `zip`. It taps them in order now, so
a source of `1, 2` and one of `3, 4` emit `(2, 3)` and `(2, 4)`. `Thread.join`
answers the thread.
