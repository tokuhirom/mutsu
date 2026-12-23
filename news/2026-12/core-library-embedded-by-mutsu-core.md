# The built-in core library is embedded by `mutsu-core`

`mutsu`'s published archive had reached the 9 MiB check that keeps it under the
crates.io limit. The Raku sources compiled into the interpreter
(`modules/Rakudo-Core/lib` and Rakudo's `RakuAST::Deparse`) are now embedded,
and shipped, by `mutsu-core`; the files themselves have not moved.
