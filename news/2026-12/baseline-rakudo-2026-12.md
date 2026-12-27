# mutsu follows Rakudo 2026.12

The Rakudo release mutsu is measured against moves from 2026.11 to 2026.12
(#23477): `$*RAKU.compiler.version` answers `v2026.12`, and the tables of core
types, method signatures and RakuAST classes are the ones that release prints.

What a program can notice:

- The error for a call no candidate accepts reads "none of these signatures
  match", where it said "matches" before.
- `Str.index` and `Str.rindex` list the `(@needles, Int:D $pos)` candidate.
- `Routine` no longer lists methods such as `op_props` and `set_op_props`.
  `Code` lists `category` and `properties`.
- The type name `AST` is gone, as in Rakudo.
- A relative or empty `$XDG_DATA_HOME` is ignored, as the XDG specification
  asks. Modules were installed below the current directory before.
