use Test;

# `cmp` orders a Complex beside a Real by the real parts; `sort`, `min` and
# `max` compared the texts.

plan 15;

is-deeply (3, 1+2i).sort.List, (1+2i, 3), 'sort';
is-deeply (-1-2i, -3).sort.List, (-3, -1-2i), 'negative numbers';
is-deeply (1+2i, 3).sort(-*).List, (3, 1+2i), 'sort by a key';
is-deeply (1+2i, 1-2i, 1, 0.5).sort.List, (0.5, 1-2i, 1, 1+2i), 'the imaginary part decides between equal real ones';
is (1+2i, NaN+1i, 0i, 3).sort.map(*.Complex.re).join(' '), '0 1 3 NaN', 'NaN comes last';
is-deeply (1+2i, 3).min(-*), 3, 'min by a key';
is-deeply (1+2i, 3).max(-*), 1+2i, 'max by a key';
is-deeply (-1-2i, -3).min, -3, 'min';
is-deeply (-1-2i, -3).max(*.self), -1-2i, 'max of a WhateverCode that changes nothing';
is-deeply ((1+2i, 3) cmp (1-2i, 3)), More, 'in a list';

# An empty list sorted by a routine is a Seq as well.
is-deeply sort(&lc, []), ().Seq, 'sort(&by, [])';
is-deeply sort(*.Int, ()), ().Seq, 'sort(*.by, ())';
is-deeply sort([]), ().Seq, 'sort([])';

is-deeply (<1+2i> cmp <NaN+1i>, <NaN+1i> cmp <1+2i>), (Less, More), 'cmp beside a NaN';
is-deeply (0i cmp <0+NaNi>, <0+NaNi> cmp 1), (Less, Less), 'a NaN in the imaginary part';
