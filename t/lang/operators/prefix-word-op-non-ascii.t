use Test;

# A prefix operator that is a word is an operator only when the word ends
# there. A letter outside ASCII continues an identifier as an ASCII one does.
plan 4;

sub prefix:<非>($x) { "op($x)" }
sub 非數($x) { "sub($x)" }
sub 數 { 3 }
constant 非零 = 7;

is 非數(5), 'sub(5)', 'a routine whose name starts with the operator';
is 非零, 7, 'a constant whose name starts with the operator';
is (非 5), 'op(5)', 'the operator before a space';
is (非 數), 'op(3)', 'the operator before another word';
