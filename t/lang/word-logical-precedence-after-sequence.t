use Test;

# `and`, `or` and their like are looser than a call without parentheses, also
# where the last argument is a sequence: `say 1, 3 ... 9 and 5` printed 5
# (#24018). This file passes under both mutsu and raku.

plan 17;

my @seen;
sub f(*@a) { @seen = @a; True }
sub no(*@a) { @seen = @a; False }

ok (f 1, 3 ... 9 and 'after'), 'and after a sequence';
is-deeply @seen, [1, 3, 5, 7, 9], '... which is the whole argument';
is (no 1 ... 3 or 'after'), 'after', 'or after a sequence';
is-deeply @seen, [1, 2, 3], '... which is the whole argument';
is (f 1, 2 and 3 ... 5).List, (3, 4, 5), 'a sequence after the operator is apart from the call';
is-deeply @seen, [1, 2], '... whose arguments end before it';
is (f 1 ... 3 ... 5 andthen 'after'), 'after', 'andthen after a chain of sequences';
is-deeply @seen, [1, 2, 3, 4, 5], '... which is the whole argument';
is (f 1, 2 ... * > 5 and 'after'), 'after', 'and after a sequence with a condition for its end';
is-deeply @seen, [1, 2, 3, 4, 5, 6], '... which is the whole argument';

my @b;
is (@b.append: 1, 2 ... 4 and 'after'), 'after', 'and after the arguments of a method call';
is-deeply @b, [1, 2, 3, 4], '... which are the sequence';

is-deeply (f (1, 2 and 3 ... 5)), True, 'in parentheses the operator is part of the list';
is-deeply @seen, [3, 4, 5], '... as it was';

for 'f(1, 2 and 3 ... 5)', 'f(3 ... 5 and 7)', 'f(1 or 3 ... 5)' -> $call {
    throws-like 'sub f(*@) { }; ' ~ $call, X::Comp, "$call is refused";
}
