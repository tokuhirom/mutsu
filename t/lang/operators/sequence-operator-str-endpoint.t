use Test;

# A Str endpoint of `...` smartmatches the generated values like
# `Str.ACCEPTS` (string form compared with `eq`), so a numeric sequence
# stops at the value whose string form equals the endpoint (#20585).

plan 6;

is-deeply (0 ... "2"), (0, 1, 2).Seq, '0 ... "2" stops at 2';
is-deeply (0 ...^ "2"), (0, 1).Seq, '0 ...^ "2" excludes the endpoint';
is-deeply (0.5, 1 ... "2.5"), (0.5, 1.0, 1.5, 2.0, 2.5).Seq, 'a Rat sequence stops at a Str endpoint';
is-deeply (1, 2, 4 ... "16"), (1, 2, 4, 8, 16).Seq, 'a geometric sequence stops at a Str endpoint';
is-deeply (1, { $_ + 2 } ... "7"), (1, 3, 5, 7).Seq, 'a closure sequence stops at a Str endpoint';
is-deeply (0 ... "x").head(4), (0, 1, 2, 3).Seq, 'a never-matching Str endpoint keeps generating';
