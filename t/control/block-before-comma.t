use Test;

# A block before a comma is the first item of a list, not a statement.

plan 9;

sub counter { my $n = 0; { ++$n }, { $n } }
my (&step, &value) = counter;
step; step;
is value(), 2, 'a routine answers two closures over one variable';
my (&other-step, &other-value) = counter;
other-step;
is other-value(), 1, '... new ones in each call';
is value(), 2, '... which leave the first ones alone';

my $ran = 0;
{ $ran++ }, { $ran++ };
is $ran, 0, 'a list of blocks runs none of them';
{ $ran = 5 };
is $ran, 5, 'a block alone runs';

my @three = do { { 1 }, { 2 }, { 3 } };
is-deeply @three».(), [1, 2, 3], 'the last statement of a do block';

sub placeholders { { $^a + 1 }, { $^a + 2 } }
is placeholders()[0](4), 5, 'a block with a placeholder';

sub spaced { { 1 } , 2 }
is spaced()[1], 2, 'a space before the comma';

sub trailing { { 7 }, }
is trailing()[0](), 7, 'a trailing comma';
