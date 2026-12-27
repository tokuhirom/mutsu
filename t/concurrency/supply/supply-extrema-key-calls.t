use v6;
use Test;

# `Supply.min`, `.max` and `.minmax` ask the key routine once for each value.
plan 4;

for <min max minmax> -> $method {
    my $calls = 0;
    my @got;
    Supply.from-list(3, 1, 4, 1, 5)."$method"({ $calls++; -$_ }).tap: { @got.push: $_ };
    is $calls, 5, "$method calls the key routine once for each value";
}

my @kept;
Supply.from-list(3, 1, 4, 1, 5).min(-*).tap: { @kept.push: $_ };
is-deeply @kept, [3, 4, 5], 'the answers go by the key';
