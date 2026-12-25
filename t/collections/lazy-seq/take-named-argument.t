use Test;

# `take` is a routine: a pair written as a named argument is accepted and
# dropped, and a pair in parentheses or with a quoted key is taken (#24144).
# This file passes under both mutsu and raku.

plan 11;

is-deeply (gather { take a => 1 }).List, (Nil,), 'take a => 1';
is-deeply (gather { take(a => 1) }).List, (Nil,), 'take(a => 1)';
is-deeply (gather { take :a }).List, (Nil,), 'take :a';
is-deeply (gather { take-rw a => 1 }).List, (Nil,), 'take-rw a => 1';
is-deeply (gather { take 1, a => 2 }).List, (1,), 'a named argument after one value';
is-deeply (gather { take 1, 2, a => 2 }).List, ((1, 2),), 'a named argument after two values';
is-deeply (gather { take a => 2 if 1 }).List, (Nil,), 'under a statement modifier';
is-deeply (gather { take (a => 1) }).List, (:a(1),), 'take (a => 1)';
is-deeply (gather { take "a" => 1 }).List, (:a(1),), 'take "a" => 1';
is-deeply (gather { take (a => 1), (b => 2) }).List, ((:a(1), :b(2)),), 'two pairs in parentheses';

my $evaluated = 0;
my @taken = gather { take a => $evaluated++ };
is $evaluated, 1, 'the value of the named argument is evaluated';
