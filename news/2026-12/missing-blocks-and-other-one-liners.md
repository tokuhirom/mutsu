# A block read as part of a statement's header is named in the error

`for 1, { }` and `if say { }` fail with "Expression needs parens to avoid
gobbling block" or "Function 'say' needs parens to avoid gobbling block", an
`X::Comp::Group` as in Rakudo, for every control statement that takes a block.
They answered with a general syntax error, or ran without a body.

Also corrected:

- `try need M`, `eager use M` and the other statement prefixes take a `use`,
  `need` or `no` statement.
- `$!a` in a method that belongs to no class is an error at compile time
  (`X::Attribute::Package` in a module or package).
- `.get`, `.getc` and `.readchars` skip a UTF-8 byte order mark at the start of
  a file.
- A window of `substr-rw` keeps the length it was asked for, and every store to
  it starts from the original string.
