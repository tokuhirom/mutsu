use Test;

# A `for` over a `gather` is suspended at each `take` and re-entered on every
# pull, and binds its parameter each time by the parameter's pre-interned
# name (#19680). The binding it shadows must come back when the loop is done,
# and each pull must see the current element.

plan 5;

sub g($n) { gather for 1..$n -> $x { take $x * 2 } }

my $x = 'outer';
my @got;
for g(3) -> $x { @got.push: $x }
is @got.join(','), '2,4,6', 'each re-entry binds the current element';
is $x, 'outer', 'the shadowed outer binding is restored after the loop';

# Nested lazy loops with the same parameter name.
sub h($n) { gather for g($n) -> $x { take $x + 1 } }
is h(3).join(','), '3,5,7', 'nested lazy loops reusing a parameter name';

# A placeholder parameter's bare alias is restored as well.
my $b = 'kept';
my @seen;
for g(2) { @seen.push: { $^b * 10 }($_) }
is @seen.join(','), '20,40', 'a placeholder block inside the lazy loop';
is $b, 'kept', 'the outer $b survives a $^b alias';
