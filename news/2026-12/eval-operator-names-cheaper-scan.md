# An EVAL finds the caller's operator routines with fewer string compares

Each string `EVAL` collects the operator routines its caller can see (`infix:<...>`,
`postfix:<!>`, ...) so its parser recognises them. Every routine and environment name was
compared against five category prefixes, each one resolving the interned name again. The name
is now read once, and its first byte rules out most names. The compiler's whole-body scan for
`:=` rebinds also searches each name for `::` once before it tries the eight pseudo-package
prefixes.

Part of the EVAL fixed-cost work of #22586 (ADR-22586 D5).
