# A closure that declares a `my` scalar is no longer slow to call

`-> $a, $b { my $x = $a + $b; $x }` cost several times what
`-> $a, $b { $a + $b }` cost, because one declaration sent every call through
the full closure entry. A `my` scalar that nothing else can reach by name now
lives in the slot of the light closure call, so pointy blocks and placeholder
blocks with such variables run about three times as fast as before.
