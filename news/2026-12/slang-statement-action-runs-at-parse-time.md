# A slang's `statement` action runs as each statement is parsed

A slang that overrides the core `statement` action now sees each statement
when the statement list commits it, before the next statement is parsed, as
rakudo runs it (ADR-21813). Before, the override ran in a pass after the
whole unit was parsed, so a lexical it declared came too late for the
statements after it.

While it runs, `$*R` answers the parser's open scopes:
`$*R.resolve-lexical($name, :current-scope-only)` finds a routine, term or
variable the scopes declare, with the routine's value when the unit imported
it, and `$*R.current-scope.merge-generated-lexical-declaration` of a
`RakuAST::VarDeclaration::Implicit::Constant` declares the name in the scope
being parsed. A later bareword then calls the routine. The action runs once
per statement range, so a memoized re-parse reuses its result.

BDD::Behave's `let(:name, { ... })` installs `&name` this way. Its slang is
defined by its `sub EXPORT` through BDD::Behave::Slang, which the parser now
recognizes as activating a slang for the importer, and `nqp::findmethod` on
the actions handle answers the core `statement` action it delegates to. A
change the action makes to the core node in place (BDD::Behave adds the
`declared-at-line` argument to `describe`) is kept, and `HLL::Compiler`
gains `lineof`. BDD::Behave's `t/let/let-bareword` now passes 12 of 12.
