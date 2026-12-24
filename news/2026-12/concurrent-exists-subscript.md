# `@a[3]:exists` is safe beside a thread that changes the array

`:exists` with a positional index could panic when another thread was shifting or
splicing the same array, because it read the length without excluding the writer
(#23599).
