use Test;

# A block that reads `$_` closes over its creator's topic. When the creator
# keeps `$_` in a parameter, the two must stay one container.

plan 7;

sub read-after($_) { my $b = { $_ + 1 }; ($b(), $_) }
is-deeply read-after(3), (4, 3), 'the creator still reads its own $_ parameter';

sub write-after($_ is copy) { my $b = -> { $_ }; $_ = 5; $b() }
is write-after(3), 5, 'the block sees a later write by the creator';

sub block-writes($_ is copy) { my $b = -> { $_ = 7 }; $b(); $_ }
is block-writes(3), 7, 'the creator sees a write by the block';

is (-> $_ { { $_ + 1 }($_) })(3), 4, 'a block called with the topic parameter';

my $c = *.&{ $_ + 1 };
is $c(3), 4, 'a WhateverCode calling a block on its argument';

my @got;
my $pairs = *.value.&{ @got.push: $_ };
$pairs('k' => 8);
is-deeply @got, [8], 'a WhateverCode calling a block on a method result';

is-deeply (1, 2).map(-> $_ { my $b = -> { $_ }; ($_, $b()) }).List, ((1, 1), (2, 2)),
    'each iteration has its own topic';
