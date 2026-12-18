# An EVAL no longer copies operator names and the caller's declarator docs

Two costs every string `EVAL` paid in Brute-force-style code:

- The parser's Whatever-currying checks run at every level of an expression. Each time they
  met a call to a user prefix or postfix operator (`3!`), they copied the operator's name into
  a fresh string just to read its prefix. They now read the interned name in place.
- An `EVAL` swaps the declarator-doc tables (`#|` docs, `.WHY`) for its own and puts the
  caller's back afterwards. The swap copied both whole tables. The tables are now shared and
  the swap copies a pointer.

Part of the EVAL fixed-cost work of #22586 (ADR-22586 D5).
