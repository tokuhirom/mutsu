# Faster parsing of integer literals and terms

Two checks the parser ran on every term got cheaper:

- A plain integer such as `3` or `45` no longer goes through the radix prefix, separator and
  exponent scans, or builds a string copy of its digits.
- When the program declares a postfix operator (`sub postfix:<!>`), each term used to build a
  list of all the declared postfix operators before checking whether one follows. That list is now
  built only when one of them actually starts at that point.

Together they save about 1% of a short `EVAL` string's cost (#22586).
