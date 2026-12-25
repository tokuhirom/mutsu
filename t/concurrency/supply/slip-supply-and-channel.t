use Test;

# `|$supply` and `|$channel` passed the object itself (RakuLaws): a slip is
# `.list.Slip`, so what they deliver is what is passed.

plan 6;

sub all-of(*@a) { @a.join(' ') }
sub two($a, $b) { "$a-$b" }

is all-of(|Supply.from-list(1, 2, 3)), '1 2 3', 'a Supply slips its values';
is two(|Supply.from-list(1, 2)), '1-2', 'to positional parameters';
is (0, |Supply.from-list(1, 2), 9).elems, 4, 'and into a list';

my $channel = Channel.new;
$channel.send($_) for 1..3;
$channel.close;
is all-of(|$channel), '1 2 3', 'a Channel slips its values';

my $again = Channel.new;
$again.send($_) for 1..2;
$again.close;
is (0, |$again, 9).join(' '), '0 1 2 9', 'and into a list';

is all-of(|Supply.from-list()), '', 'an empty Supply slips nothing';
