# A statement is dispatched on its leading word

The parser tried each of its 64 statement parsers in order on every statement:
`use`, `import`, `class`, `say`, `if`, `while`, and so on. Most of them start
with a keyword test, so on `$x = 1;` they all failed at once. Each failure
still cost a call, a keyword probe and an error the dispatcher kept for the
best-error report.

Each parser now lists the leading words it can start with. A parser that may
start anywhere -- a declaration, a sigil, a label, a block, a known call --
is listed as `ANY`. The dispatcher reads the statement's leading word once and
skips the keyword-led parsers that cannot match it.

The report is unchanged:

- When no parser matches, the skipped parsers are run after all and their
  errors offered in table order, so a failing statement reports exactly the
  error it did before. A unit test runs every failing case through a copy of
  the old loop and compares the errors.
- Those errors are made only when the expression-statement fallback fails
  too, so an expression statement pays nothing for them.
- An active `L10N` vocabulary, which lets a keyword have another spelling,
  turns the gating off.

On `bench-threads-serial` the parse goes from 2.62M to 2.52M instructions
(-3.8%).
