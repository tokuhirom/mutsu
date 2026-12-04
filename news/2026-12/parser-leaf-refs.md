# The parser stops reaching into the runtime for three lower things

Four of the parser's seven upward references named something that does not
live in the runtime at all, or does not need to (#10779):

- The slang activation types `SlangRuleOverride` and `SlangUseArg` are
  defined in the leaf `slang_link`. The parser named them through their
  re-export in `runtime::slang_activation`, and now names them where they
  are defined.
- `parse_complex_str` lives in `value::str_numeric`. The parser reached it
  through the runtime's re-export, and now calls it directly.
- `source_has_no_precompilation` is a text scan for the
  `no precompilation` pragma. It was an `Interpreter` method that the
  parser's module scan called, and it moves into the parser
  (`parser::stmt::simple::precomp_pragma`). The run-time module loader
  calls it there.

No behaviour changes. The `check-layer-deps` baseline drops from 7 upward
references to 3. What remains are true parse-time calls: the regex
structural validator, used twice, and `Rat` division for an allomorph
literal.
