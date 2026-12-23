use Test;

plan 6;

# `*` at the end of a zip operand repeats its last element; an operand that is
# only `*` repeats `Any` (#23302).
is-deeply ((*,) Z (1, 2)), ((Any, 1), (Any, 2)).Seq, '(*,) Z list';
is-deeply ((1, 2) Z (*,)), ((1, Any), (2, Any)).Seq, 'list Z (*,)';
is-deeply zip((*,), (1, 2)), ((Any, 1), (Any, 2)).Seq, 'zip((*,), list)';
is-deeply ((*,) Z <a b> Z 1..3), ((Any, "a", 1), (Any, "b", 2)).Seq, 'three operands';
is-deeply ((1, *) Z <a b c>), ((1, "a"), (1, "b"), (1, "c")).Seq, 'an element before `*`';
is-deeply ((*,) X (1, 2)), ((*, 1), (*, 2)).Seq, 'X takes the `*` as it is';
