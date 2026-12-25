# Built-in routines are compared with rakudo for every argument shape

An integration test now calls about 60 built-in routines and operators with 19
shapes of argument (a list, an itemized list, a range, a hash, a native array,
...) and compares 2,658 results with rakudo's. The cells that still differ, 368
at the start, are listed in `tests/fixtures/builtin-binding/open.tsv`; a fix
takes its cells off the list, and no fix may add one (ADR-23782, #23782).
