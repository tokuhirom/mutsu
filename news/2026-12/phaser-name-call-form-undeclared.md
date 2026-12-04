# `BEGIN(...)` with no routine named `BEGIN` is an undeclared routine

A phaser keyword directly followed by `(` is a call of a routine with that name,
not the phaser. Rakudo separates the two by the space:

- `BEGIN (1 + 2)` is the phaser;
- `BEGIN(1 + 2)` calls a routine named `BEGIN`.

When no such routine is declared, rakudo rejects the call at compile time
(#20213). Mutsu ran `BEGIN(1 + 2)` as a phaser. `INIT(...)`, `ENTER(...)` and
the other phaser names got past the compile-time check, because it skipped any
capitalised name outside `EVAL`; they then failed at run time with
`Unknown function`.

```raku
say BEGIN(1 + 2);
# ===SORRY!=== Undeclared routine: BEGIN used at line 1
```

The undeclared-routine check now covers a phaser keyword in call form. The
parser also builds every `BEGIN` it accepts as the phaser node, including the
braced and braceless forms that used to become a call to a built-in `BEGIN`
routine, so that built-in is gone. A routine the program declares with a phaser's
name is still called.
