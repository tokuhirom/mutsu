# Compiled method bodies loop over a Hash's keys

The specializing tier (ADR-22739) compiled `for ^$n -> $i { ... }` loops
only. A method that walks a Hash, as `for %!kids.keys -> $k { ... }` or
`for $other.kids.keys -> $k { ... }`, ran on a full frame.

Such a loop now runs in the compiled body. It takes the keys once when the
loop starts, as the frame's loop takes them from the `Seq` that `.keys`
returns, and a frame that has to take over in the middle of an iteration
continues the loop at that key. The loop stays on the frame when a role is
mixed into the Hash, the Hash has typed keys, or a user changed what `keys`
means.

The loop bodies can now also read a `%!h` attribute, `%h{$k}` for a key the
Hash holds, and `%h{$k}:exists` / `:!exists`. A loop whose body still holds
an op the tier does not compile is left to the frame, and the rest of the
method compiles without it, as before. Test:
`t/oo/method/method-spec-tier-keys-loop.t`.
