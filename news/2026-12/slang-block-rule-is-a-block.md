# A slang's `<block>` is always a block

A slang production that calls the core `block` rule went through the
statement-level block parser. That parser reads braces holding nothing or
pairs as a hash composer, and it treats text after the closing brace as
possibly continuing an expression. A recent fix taught it that any symbol
after a statement-leading hash continues the expression. After that, EEL's
pattern `[ {} ]*` failed to parse with "Missing required term after infix"
(#20026).

The slang's `<block>` now parses a block and stops at its closing brace, as
rakudo's does. What follows the brace belongs to the slang's own token.
