# `use v6.X` is its own statement

The parser used to read `use v6.d` as a `use` of a module named `v6` whose
argument was the version text. The compiler, several runtime scans and the
RakuAST view recognised it by that name, and every generic "is this a `use`"
check counted it as a module load. It is now a typed `Stmt::LanguageVersion`
holding the version as written. The compiler emits nothing for it, and the
`.AST` view maps it straight to `RakuAST::Statement::LanguageVersion`. Each
place that used to see it as a `use` was audited, and behaviour is unchanged.
This is family 3 of the reading (A) work (#15761), recorded in the Proposed
ADR-21160.
