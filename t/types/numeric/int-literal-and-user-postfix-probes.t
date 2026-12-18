use Test;
plan 14;
# Plain integer literals and terms with no user postfix take short paths in
# the parser (#22586); every other literal form keeps the full scan.
is 3, 3, 'a one-digit literal';
is 45 + 1, 46, 'a literal followed by an operator';
is 0x1F, 31, 'a radix prefix';
is 1_000, 1000, 'an underscore separator';
is 3e2, 300e0, 'an exponent';
is (1..3).elems, 3, 'a literal followed by ..';
is 5i, Complex.new(0, 5), 'an imaginary suffix';
is 123456789012345678, 123456789012345678, 'eighteen digits';
is 1234567890123456789012, 1234567890123456789012, 'a big integer';
is [8, 9].sum, 17, 'literals closed by , and ]';
sub postfix:<!>($n) { [*] 1..$n }
sub postfix:<k>($n) { $n * 1000 }
sub postfix:<kV>($n) { $n * 7 }
is 5!, 120, 'a user postfix';
is 3k, 3000, 'a word postfix';
is 2kV, 14, 'the longest word postfix';
is 4! + 1, 25, 'a user postfix before an operator';
