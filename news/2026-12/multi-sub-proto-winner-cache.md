# A call through a `{*}` proto reuses its multi winner for the same argument types

A `proto sub b(Int:D $k, Numeric:D $x) {*}` in front of its `multi` candidates made every call
match the proto's own signature again before resolving the winner. When the proto's parameters
depend only on argument types and definedness (no `where`, literal or subset), the winner is now
recorded under the argument type keys, as a plain `multi` call's is, and later calls with the same
types go straight to it. One such call costs 12.3k instructions, down from 23.8k.
