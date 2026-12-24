use Test;

# A `my sub` in a block reads the variables of the running call of the block,
# also when another sub calls the block (#23606).

plan 4;

sub calls(&c) { c(1), c(3), c(5) }

is-deeply calls(-> $p { my $m = $p; my sub text($y) { $m.base(10) }; text(3) }),
    ('1', '3', '5'), 'a block called by a sub';
is-deeply calls(-> $p { my $m = $p; my sub text($y) { "$y-{ $m.fmt('%02d') }" }; text(0) }),
    ('0-01', '0-03', '0-05'), 'in an interpolated block';
is-deeply calls(sub ($p) { my $m = $p; my sub text($y) { $m.base(10) }; text(3) }),
    ('1', '3', '5'), 'an anonymous sub called by a sub';

my $outer = 1;
sub outer-text($y) { $outer.base(10) }
my @seen;
for 1, 2, 3 { $outer = $_; @seen.push: outer-text(0) }
is-deeply @seen, ['1', '2', '3'], 'a mainline variable stays live';
