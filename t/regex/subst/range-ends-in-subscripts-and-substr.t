use Test;

# How a Range with unusual ends reads as a subscript, as the argument of
# `.substr` and as a number, and what `.trans :squash` and `Regex ~~ Str`
# make of their operands.

plan 32;

my @a = 5, 6, 7;
is-deeply @a[1..True], (6,), 'a Bool as the last index of a range subscript';
is-deeply @a[False..True], (5, 6), 'a Bool on both ends';
is-deeply @a[True..2], (6, 7), 'a Bool as the first index';

my $s = 'abcdefg';
is $s.substr(2..4), 'cde', 'a range inside the string';
is $s.substr(2..100), 'cdefg', 'a range past the end';
is $s.substr(3..*), 'defg', 'an open range';
is $s.substr(3..Inf), 'defg', 'a range up to Inf';
is $s.substr(3..*-2), 'defg', 'a range up to a position from the end';
is $s.substr(3..2), '', 'an empty range';
is $s.substr(4..3), '', 'an empty range further on';
is $s.substr(3^..^4), '', 'an empty range with excluded ends';
is $s.substr(7..9), '', 'a range right behind the string';
throws-like { $s.substr(5..1) }, Exception, message => /'Substring length (-3) cannot be negative'/,
    'a range that ends ahead of its start';
throws-like { substr($s, 5..1) }, Exception, message => /'cannot be negative'/,
    'the same with the routine';
throws-like { $s.substr('10'..'9').Str }, Exception, 'a range of strings that starts outside';
throws-like { $s.substr(-2..2).Str }, X::OutOfRange, 'a range that starts ahead of the string';
throws-like { $s.substr(8..9).Str }, X::OutOfRange, 'a range that starts behind the string';

my $t = 'abcdefg';
$t.substr-rw(1..2) = 'x';
is $t, 'axdefg', 'an assignment to the substr-rw of a range';
throws-like { $t.substr-rw(5..1) = 'x' }, X::OutOfRange, 'substr-rw of a range that ends ahead of its start';
is $t, 'axdefg', 'the refused assignment changes nothing';

dies-ok { (1..Inf) div 5 }, 'an endless range has no count for div';
dies-ok { (0..Inf) div 1 }, 'the same from zero';
is (1..5) div 2, 2, 'a range with an end is its count';
nok ('1'..'10').iterator.is-monotonically-increasing, 'a range of strings is not monotonic';
ok (1..10).iterator.is-monotonically-increasing, 'a range of numbers is';

is 'aab'.trans(<a a> => <b c>, :s), 'bb', 'with :squash the first of two equal keys counts';
is 'aab'.trans('aba' => 'xyz', :s, :d), 'xy', 'the same with :delete';
is 'aab'.trans('aba' => 'xyz', :d), 'zzy', 'without :squash the last one counts';

sub warned(&code) {
    my @said;
    my $got = do { CONTROL { when CX::Warn { @said.push(.message); .resume } }; code() };
    ($got, @said.join('|'))
}
my ($got, $said) = warned({ /a/ ~~ '' });
is $got, True, 'an anonymous regex smartmatches the empty string';
like $said, /'Regex object coerced to string'/, 'and warns about it';
($got, $said) = warned({ /a/ ~~ 'a' });
is $got, False, 'it does not match its own source';
like $said, /'Regex object coerced to string'/, 'and warns there too';
