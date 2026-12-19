# NQP's null survives a scalar assignment

`my $t = nqp::atkey(nqp::hash(), "x"); say nqp::isnull(nqp::decont($t))`
printed `0`: mutsu spelled NQP's null as `Nil`, which a scalar assignment
resets to `Any`. `nqp::null` and `nqp::atkey` of a missing key now answer
rakudo's `VMNull`, which stays null in a scalar; `nqp::isnull` and
`nqp::ifnull` accept it (#22809).
