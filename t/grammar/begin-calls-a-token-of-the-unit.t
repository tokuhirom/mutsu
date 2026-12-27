use v6;
use Test;

# A regex in a `BEGIN` calls a `token` the unit declared above it.

plan 5;

my token letter { a }
my regex pair { <letter> b }
my rule spaced { a b }

my $in-block;
BEGIN { $in-block = ~('xa' ~~ /<letter>/) }
is $in-block, 'a', 'in a BEGIN block';

my $value = BEGIN { 'xab' ~~ /<pair>/ };
is ~$value, 'ab', 'in a BEGIN that gives a value';
is ~$value<pair><letter>, 'a', 'with the captures of the token it calls';

my $rule = BEGIN so 'a b' ~~ /<spaced>/;
ok $rule, 'a rule';

sub finds($text) { ~($text ~~ /<letter>/) }
my $called = BEGIN finds('cat');
is $called, 'a', 'through a sub';
