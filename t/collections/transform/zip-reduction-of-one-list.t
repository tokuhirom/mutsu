use Test;

# `[Z]` and `[X]` with one operand take the rows of the list it is, in a
# variable or itemized as well (#26103).

plan 11;

is-deeply ([Z] $((1, 2), (3, 4), (5, 6))), ((1, 3, 5), (2, 4, 6)).Seq, '[Z] of an itemized List';
is-deeply ([X] $((1, 2), (3, 4))), ((1, 3), (1, 4), (2, 3), (2, 4)).Seq, '[X] of an itemized List';
is-deeply ([Z+] $((1, 2), (3, 4))), (4, 6).Seq, '[Z+] of an itemized List';

my $list = ((1, 2), (3, 4));
is-deeply ([Z] $list), ((1, 3), (2, 4)).Seq, '[Z] of a List in a scalar';
is-deeply ([X+] $list), (4, 5, 5, 6).Seq, '[X+] of a List in a scalar';

my @rows = [1, 2], [3, 4];
is-deeply ([Z] @rows), ((1, 3), (2, 4)).Seq, '[Z] of an array';
is-deeply ([X] @rows), ((1, 3), (1, 4), (2, 3), (2, 4)).Seq, '[X] of an array';
my @one = [1],;
is-deeply ([Z] @one), ((1,),).Seq, '[Z] of an array of one row';
is-deeply ([X] @one), ((1,),).Seq, '[X] of an array of one row';
is-deeply ([Z] @one.reverse), ((1,),).Seq, '[Z] of its reverse';

# The rows of an Array in a scalar are items of their own.
my $array = [[1, 2], [3, 4]];
is-deeply ([Z] $array), (($[1, 2], $[3, 4]),).Seq, 'an Array in a scalar is one row';
