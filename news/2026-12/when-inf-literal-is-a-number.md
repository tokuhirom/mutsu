# `when Inf` matches only infinity

A `when Inf` clause matched every topic, because the `when` op took a `Num`
Inf as the Whatever of `when *`. `*` is its own value now, so `when Inf`
smartmatches numerically as `$_ ~~ Inf` does, and only `when *` matches
everything. Found with Avro, whose IEEE float encoder returned the bit
pattern of infinity for every finite number.
