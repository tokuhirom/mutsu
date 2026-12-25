# `.grep` with a block that only reads its element runs without a loop of its
# own; what it answers, and in which order its block runs, stay the same.
use Test;

plan 21;

my @a = 5, 2, 8, 1;
is-deeply @a.grep({ $_ > 2 }).List, (5, 8), 'a topic block';
is-deeply @a.grep(-> $x { $x > 2 }).List, (5, 8), 'a parameter';
my $limit = 4;
is-deeply @a.grep({ $_ > $limit }).List, (5, 8), 'a captured variable';
is-deeply @a.grep(* > $limit).List, (5, 8), 'a WhateverCode';
is-deeply @a.grep({ $_ > 2 }, :k).List, (0, 2), ':k';
is-deeply @a.map({ $_ + 1 }).grep({ $_ > 2 }).List, (6, 3, 9, 2).grep(* > 2).List, 'after a map';
$_++ for @a.grep({ $_ > 4 });
is-deeply @a, [6, 2, 9, 1], 'the matches are the element containers';

my @seen;
my $seq = (1..10).grep({ @seen.push($_); $_ %% 2 });
is $seq.head(2).List, (2, 4), 'the first two';
is-deeply @seen, [1, 2, 3, 4], 'tested no further than needed';

is-deeply @a.grep({ next if $_ == 2; True }).List, (6, 9, 1), 'next';
is-deeply @a.grep({ last if $_ == 9; True }).List, (6, 2), 'last';
is-deeply @a.grep({ when 2 { True }; default { False } }).List, (2,), 'when';
is-deeply <ab cd ae>.grep({ /a/ }).List, <ab ae>, 'a block answering a Regex';
is-deeply (1, 'x', 2).grep(Int).List, (1, 2), 'a type';
is-deeply @a.grep(-> $x, $y { $x > $y }).List, ((6, 2), (9, 1)), 'two at a time';

my @r = [1, 2], [3, 4];
is-deeply @r.grep({ $_[0] > 1 }).List, ([3, 4],), 'an element of an element';
is-deeply @r.grep(-> $p { $p[1] == 2 }).List, ([1, 2],), 'of a parameter';

my $died = (1, 2, 3).grep({ die 'no' if $_ == 2; True });
dies-ok { $died.eager }, 'a block that dies';

my $n = 0;
is-deeply (1..40).grep({ $n++; $_ > 38 }).List, (39, 40), 'a longer list';
is $n, 40, 'one call an element';
is-deeply (1..40).grep({ $_ %% 13 }).List, (13, 26, 39), 'a closed predicate on a longer list';
