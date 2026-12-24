use Test;

# A string that is one vulgar fraction is a number; another character whose
# value is a fraction is not (#23677). Measured on rakudo 2026.11.

plan 8;

is '½'.Num, 0.5e0, '½';
is '⅞'.Num, 0.875e0, '⅞';
is '⅐'.Rat, 1/7, '⅐';
is '¼'.Int, 0, '.Int cuts the fraction off';

for 'TIBETAN DIGIT HALF ONE', 'BENGALI CURRENCY NUMERATOR ONE', 'AEGEAN WEIGHT FIRST SUBUNIT',
    'MALAYALAM FRACTION ONE HALF' -> $name {
    my $c = $name.uniparse;
    throws-like { $c.Int }, X::Str::Numeric, $name;
}
