use Test;

plan 6;

# A set operator's assignment form on a fresh declaration starts from the
# operator's empty value (#22991).
my $a ∪= 2;
is-deeply $a, set(2), 'my $a ∪= 2';
my $b (|)= 3;
is-deeply $b, set(3), 'my $b (|)= 3';
my $c ∩= 2;
is-deeply $c, set(), 'my $c ∩= 2';
my $d (-)= 2;
is-deeply $d, set(), 'my $d (-)= 2';
my $e ⊎= 2;
is-deeply $e, bag(2), 'my $e ⊎= 2';
my @seen;
for ^2 { my $n ∪= $_; @seen.push: $n }
is-deeply @seen, [set(0), set(1)], 'a fresh variable on every iteration';
