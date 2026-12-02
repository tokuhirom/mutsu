# A compile error caught from EVAL gists as a compile error

A compile-time error caught from `EVAL` now has rakudo's `X::Comp` gist (#19994). Before, its `.gist` was the bare message, and sometimes a run-time backtrace:

```raku
try EVAL q[sub f(Int $x) {}; f("hi")]; say $!.gist;
# ===SORRY!=== Error while compiling EVAL_0
# Calling f(Str) will never work with declared signature (Int $x)
# at EVAL_0:1
# ------> sub f(Int $x) {}; <HERE>f("hi")
```

- **Gist.** `Exception.gist` renders an exception that `.is-compile-time` as `X::Comp.gist` does: the `===SORRY!===` heading, the message, `at FILE:LINE`, the excerpt around `<HERE>` and any expectations. An `X::Undeclared::Symbols` report already names each symbol's line, so its gist is the heading and the report.
- **Refuted calls.** A refuted call carries `.pre`, `.post` and its file. The file is the unit's `$?FILE` (`EVAL_0`), as for rakudo's other CHECK-time errors. Where the program declares `X::Comp` as Raku source, the position is set through the role's `SET_FILE_LINE` and `SET_PRE_POST`.
- **Undeclared routines.** An undeclared routine also names the unit by its `$?FILE`.
- **Parse errors.** A parse error is marked `.is-compile-time` and names the unit joined onto `$*CWD`, as before. Its `.pre`/`.post` now come from the same routine as `Origin::Source.prepost-of-pos`: at most 40 characters of the line on each side, with `<BOL>`/`<EOL>` for an empty side.
