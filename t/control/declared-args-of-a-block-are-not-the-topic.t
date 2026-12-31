use Test;

# `my @_` / `my %_` in a block, read while `$_` holds something: the topic is
# another variable.

plan 4;

$_ = 9;
my $seen;
{ my @_ = 3, 4; $seen = @_.raku }
is $seen, '[3, 4]', 'a declared @_ in a block is not the topic';
{ my %_ = a => 3; $seen = %_.raku }
is $seen, '{:a(3)}', 'nor is a declared %_';
is $_, 9, 'and the topic is left alone';
sub f { my @_ = 5, 6; @_.sum }
is f(), 11, 'in a sub';
