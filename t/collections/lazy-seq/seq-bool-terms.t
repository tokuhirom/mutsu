use Test;

# A sequence that starts with one Bool steps with `.succ`, and `False` as the
# endpoint accepts no term (#24144). This file passes under both mutsu and raku.

plan 10;

is-deeply (True ... *)[^3], (True, True, True), 'True ... *';
is-deeply (False ... *)[^3], (False, True, True), 'False ... *';
is-deeply (False ... True).List, (False,), 'True accepts the first term';
is-deeply (True ... 3)[^4], (True, True, True, True), 'True ... 3 does not count';
is-deeply (True ... 0).List, (True, False), 'True ... 0 steps back';
is-deeply (True ... False)[^3], (True, True, True), 'True ... False';
is-deeply (False ... False)[^3], (False, True, True), 'False ... False';
is-deeply (1 ... False)[^4], (1, 2, 3, 4), '1 ... False';
is-deeply (5, * + 1 ... False)[^3], (5, 6, 7), 'a generator up to False';
is-deeply (True ... "a")[^3], (True, True, True), 'True ... "a"';
