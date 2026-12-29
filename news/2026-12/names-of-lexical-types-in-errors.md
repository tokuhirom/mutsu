# Lexical types in error messages, and stores to the name of a type

An error about a class declared with `my` could name it by its internal key
(`Cannot look up attributes in a P 1 type object`); it is named as written now.
`P = 5`, `P<a> = 5` and `push P, 1` on the name of such a class were accepted
and did nothing. They are refused with `X::Assignment::RO`, as for `Int`.

More differences from Rakudo are gone:

- `NFC.new` and the other normalization types say that they cannot be created
  directly.
- `uniparse` reads code point labels such as `<control-000A>`.
- `pop` and `shift` of an empty `Buf`, a `splice` outside it and `$buf[*-5]`
  before its start answer a `Failure`.
- `Buf.reverse`, `Buf.join` and `Buf.Capture` refuse the type object.
- `sleep` with text that is no number, or with an object that has no
  `Numeric`, no longer sleeps forever.
- A method call on a role whose type parameter has no default
  (`role R[::T] { method m { } }; R.m`) throws
  `X::Role::Parametric::NoSuchCandidate`.
