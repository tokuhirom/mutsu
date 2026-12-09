# A gather pull checks the body's own names before the consumer's chain

After each pull of a lazy `gather`, the names the body wrote are merged back
into the consuming scope. A name the body declares itself never merges back,
and a name the consumer does not bind is skipped too. The loop asked the second
question first. That question walks the consumer's env chain, and inside a
module's closures it also probes every capture fallback on the chain. The first
question is a set lookup. Asking it first gives the same answer at a lower
cost: `@A000793[^38]` through Math::Sequences runs about 24M fewer instructions
(-0.5%, #19680).
