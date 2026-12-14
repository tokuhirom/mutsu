use v6;
# A 0-argument method call in a routine body compiled to TRIR (`$s.chars`)
# on a plain Str/Int receiver is answered from the method-table row the call
# site remembers (#18209). A user `augment` of the receiver's type must still
# win, and one site called with receivers of different types must give each
# its own answer.
#
# `augment` takes effect at compile time in raku, so it lives up front.
use MONKEY-TYPING;
augment class Int { method chars() { 99 } }
use Test;
plan 6;

sub f($s) { $s.chars }
sub n($s) { $s.Numeric }

is f("hello"), 5, 'Str.chars from a TRIR body keeps the built-in row';
is f(42), 99, 'an augmented Int.chars (from Cool) is honoured from a TRIR body';
is f("hello"), 5, 'the same site answers a Str receiver again';
is f(True), 99, 'a Bool receiver (an Int) at the same site sees the augment too';
is n("42"), 42, 'Str.Numeric from a TRIR body';
my $sum = 0;
$sum += f("abc") for ^100;
is $sum, 300, 'a warm site keeps answering';
