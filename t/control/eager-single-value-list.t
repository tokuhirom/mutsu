use Test;

plan 6;

# `eager` of a single plain value is the one-element list (#22991).
is-deeply (eager 1), (1,), 'eager 1';
is-deeply (eager "a"), ("a",), 'eager a string';
is-deeply (eager Nil), (Nil,), 'eager Nil';
my $x = 5;
is-deeply (eager $x), (5,), 'eager a scalar variable';
is-deeply (eager 1, 2), (1, 2), 'eager a list is unchanged';
my @a = 1, 2;
is-deeply (eager @a), [1, 2], 'eager an array keeps it';
