use Test;

# The text of a Duration or an Instant is the Str of the Rat it holds.

plan 6;

my $d = Duration.new(10**20);
is ~$d, '100000000000000000000', 'a Duration past the native integers';
is $d.raku, 'Duration.new(100000000000000000000.0)', 'its .raku';
is ~Duration.new(10**25 + 0.5), '10000000000000000000000000.5', 'a fraction is kept';
is ~Duration.new(1/3), '0.333333333', 'nanoseconds';
is ~Duration.new(5), '5', 'whole seconds have no point';
is Duration.new(5).raku, 'Duration.new(5.0)', 'but do in .raku';
