use Test;

# Asking a junction for its truth or definedness asks its eigenstates, and
# asking a Failure handles it. Only those it asks: `any` stops at the first true.

plan 14;

sub junction() { any(+"x", 42) }
sub shows(Mu $j) { (try { $j.gist; True }) // False }

for (
    'if'      => -> $j { if $j { } },
    'so'      => -> $j { so $j },
    '.so'     => -> $j { $j.so },
    '.Bool'   => -> $j { $j.Bool },
    'not'     => -> $j { not $j },
    'with'    => -> $j { with $j { } },
    '//'      => -> $j { $j // 1 },
    'defined' => -> $j { defined $j },
    '.defined' => -> $j { $j.defined },
) {
    my $j = junction;
    .value.($j);
    ok shows($j), "{.key} handles a Failure in a junction";
}

{
    my $j = junction;
    nok shows($j), 'one that was not asked still throws';
}
{
    my $j = any(42, +"x");
    $j.so;
    nok shows($j), 'any does not ask past the first true';
}
{
    my $j = none(+"x");
    ok $j.so, 'none of a Failure is true';
    ok shows($j), 'and handles it';
}
{
    my $j = any(any(+"x"), 42);
    $j.so;
    ok shows($j), 'in a nested junction';
}
