# A grammar call runs a wrapped lexical token's wrapper

A `<name>` call that reached a lexical token (`my token`, or one a module
exports) ignored the token's `.wrap` chain. The chain was filed under the
package the token was declared in, and the call searched only the grammar's
MRO. Fixing that exposed the rest of what Regex::FuzzyToken needs (#22259):

- a wrapper's `$m but Role` result is now the capture its caller files;
- `callsame` hands a slurpy `*@words` argument to the token's code blocks;
- a slurpy that holds a Regex is bound for the match;
- each `sub EXPORT` call's token clone keeps its own wrap chain, so a second
  `use` no longer stacks a second wrapper on the first clone.

All four of Regex::FuzzyToken's test files now pass.
