unit module WhereMod;

sub known-region($region) { $region eq 'eu' | 'us' }

our sub offers(Str :$region where { $region ~~ '' | known-region($region) } = '') {
    "offers[$region]"
}

our sub pick-one($n where { known-region($n) || $n eq 'any' } = 'any') { "pick[$n]" }
