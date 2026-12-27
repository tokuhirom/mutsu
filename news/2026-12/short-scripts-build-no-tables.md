# Short scripts no longer build tables they hardly use

The first method call of a program used to look at the names of all 1,600 built-in methods, and the
first question about a type at every built-in type. Lists of names were turned into numbers as soon as
one of them was compared. A long program gets that time back, but a script of a few lines does not.
These tables now fill entry by entry, and a list is searched as plain text the first few times.

A three-line script with a sub and a loop runs 22% fewer instructions, and 7.9 ms instead of 8.5.
`string-concat` takes 10.8 ms instead of 11.5 and `method-call` 12.6 instead of 13.9.
