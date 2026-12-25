# `.Capture` of a list names a Pair that sits in a variable

`my $p = :a(1); (1, $p).Capture` answered `\(1, "a" => 1)`. It is
`\(1, :a(1))` now, also for a Seq, a Channel and a Supply.
