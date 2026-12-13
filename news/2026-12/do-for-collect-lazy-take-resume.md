# A `do for` keeps its values across a lazy `take`

In a `gather` that is consumed lazily, a collecting `for` loop
(`my @l = do for ... { take ...; $value }`) suspends at each `take` and resumes
there. The values its earlier iterations had collected were dropped at each
suspension, so `[+] do for 0, 1, 0 -> $n { take 'a'; $n }` summed to 0 under
`.say for gather { ... }`. The collected values now travel with the loop's resume
state. Prometheus::Client's histogram `_count` samples are right again.
