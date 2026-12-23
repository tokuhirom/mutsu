# `$junction ~~ T` when the matcher takes the junction itself

`any(1,2) ~~ Junction:D`, a subset of `Junction` and an object whose `ACCEPTS`
has a `Mu` or `Junction` parameter now get the junction whole, in one call.
Before, only the bare names `Junction` and `Mu` did, and everything else was
matched once per eigenstate. `Mu` itself threads, as in rakudo
(`none(1,2) ~~ Mu` is False), and a junction topic threads before a junction
matcher (`any(1,2) ~~ all(1,2)` is False).

What an `ACCEPTS`, a matcher block, a `where` clause or a `<?{ }>` assertion
returns is read through its own `Bool` method. A `multi method m(Junction $j)`
with no other candidate also takes a junction argument whole (#23210).
