use v6.c;
use Test;

# `(<+)`, `(>+)` and their Unicode spellings exist in 6.c only.

plan 5;

ok set(1) (<+) set(1, 2), '(<+)';
ok set(1, 2) (>+) set(1), '(>+)';
ok set(1) ≼ set(1, 2), '≼';
ok set(1, 2) ≽ set(1), '≽';
nok set(1, 3) (<+) set(1, 2), 'a set that is not covered';
