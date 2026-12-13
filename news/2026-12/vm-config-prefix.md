# `$*VM.config<prefix>` and `$*VM.prefix` name the install prefix

`$*VM.config` had no `prefix` key and `$*VM.prefix` returned the string
`mutsu`. TinyCC::Resources::Win64 builds a constant from
`$*VM.config<prefix>.IO.child('bin/libtcc.dll')` at load time, so the REA dist
failed to load with `No such method 'IO' for invocant of type 'Any'` (#21792).

Both now report the directory above the running executable's `bin/`, the
place MoarVM records as its install prefix.
