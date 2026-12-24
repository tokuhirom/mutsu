# IO::Path and IO::Spec follow one set of path rules

`IO::Spec::Unix`, `Win32`, `Cygwin` and `QNX` and the lexical methods of
`IO::Path` each had their own string handling, and they disagreed with each
other and with rakudo (#23514). Both now answer from
`src/runtime/native_io/io_spec_lexical.rs`, which holds rakudo's rules for the
four classes; 50,840 generated `IO::Spec` calls agree with rakudo.

What changes on a Unix system:

- `\` and `C:` are ordinary characters: `'a\b'.IO.basename` is `a\b`.
- `'//.hidden/b'.IO.sibling('foo')` stays in the directory.
- `'foo'.IO.extension('bar')` is `foo.bar`; it left the path alone before.
- `.absolute($base)` with a relative base is absolute.
- `.raku` escapes `$`, `@`, `%`, `&` and `{`, so it can be evaluated.
- `IO::Path.new('foo', 'bar')` dies instead of dropping the second argument.

`Str.succ` and `.pred` only change a string whose part before the first `.`
ends in a letter or digit (`'a/'.succ` is `a/`), and know the digits of every
script, Cyrillic letters and the enclosed numbers.
