# `EVAL` of an expression costs a seventh less

The parser asks for declared operators only where one that was declared could
start, and computes where a term was written only for a parse that keeps it.
A sub called through its code value (`&f`, or an operator an `EVAL` calls)
reads the variables of its declaring scope from its own frame after the first
read of a call. Calling a bare block no longer walks its body to see whether
it reads `@_`. `.flat`, `.Array`, `.join` and the like of a temporary `Seq` no
longer copy its elements first.

An `EVAL` in the loop of Anton's Brute-force benchmark costs 182k instructions
instead of 211k (#23291).
