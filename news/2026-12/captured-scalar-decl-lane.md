# `my $x = ...` shared with a closure has a short store

A routine's `my $k = $m` whose `$k` a closure in the same routine reads went
through the general store and its by-name bookkeeping on every call. It now
builds the shared container directly, so a sub that contains a closure costs
less even on the calls that never create it.
