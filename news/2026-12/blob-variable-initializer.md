# `my @a is blob8 = 1, 2` takes its initializer

A variable declared as `blob8`, `blob16`, `blob32`, `blob64` or `utf8` is built
from its initializer instead of refusing it as a second assignment. `is
Buf[int16]` and `is Blob[int16]` declare that type; they gave a plain Array.
