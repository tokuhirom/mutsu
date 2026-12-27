# `our $x` and `our constant x` of one package are two names

- `module M { our $e = 3; our constant e = 5 }` keeps both: `$M::e` is 3 and `M::e` is 5.
  They shared one entry, so the later declaration won.
- `M::O` finds the class of `module M { sub O { }; class O { } }`.
- `import M` brings in a constant `e`, `pi` or `i` of a module of the same file, ahead of the
  core term.
