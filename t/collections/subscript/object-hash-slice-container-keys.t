use Test;

plan 5;

my subset Left;
my subset Right;
my %values{Mu};
%values{Left} = 1;
%values{Right} = 2;

my @keys = Left, Right;
my $alias := @keys[0];
is-deeply %values{@keys}.List, (1, 2), 'an object-hash slice reads the values of its key cells';
is %values{@keys[0]}, 1, 'a single-key read selects the same value';
$alias = Right;
is-deeply %values{@keys}.List, (2, 2), 'a slice sees the updated key through its alias';

my %typed{Int};
%typed{7} = 'seven';
my @typed-keys = 7, 8;
my $typed-alias := @typed-keys[0];
is-deeply %typed{@typed-keys}.List, ('seven', Any), 'typed keys and missing-key defaults survive a slice';
$typed-alias = 8;
is-deeply %typed{@typed-keys}.List, (Any, Any), 'replacing a typed key with a missing key updates the slice';
