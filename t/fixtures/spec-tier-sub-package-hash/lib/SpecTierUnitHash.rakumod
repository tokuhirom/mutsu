unit module SpecTierUnitHash;

my %seen;
my $misses = 0;

our sub look($a, $b) is export(:unit) {
    my $key = $a ~ '|' ~ $b;
    return %seen{$key} if %seen{$key}:exists;
    $misses++;
    %seen{$key} = $a + $b;
    return %seen{$key};
}
our sub clear() { %seen = %() }
our sub misses() { $misses }
