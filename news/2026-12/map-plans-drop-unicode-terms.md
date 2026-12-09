# A `.map` plan no longer carries a module's Unicode constants

Each `.map`/`.grep` call builds a plan of the captured names its callback's
body can reach. Names the body cannot reach (a type, a sigilless term or a
package variable it never mentions) are left out, so they are not installed
into the consuming frame and restored again for every call.

The test for "a sigilless term" accepted only ASCII identifiers, and it did not
recognize a term's `constant` marker or bound-decont record at all. So in
Math::Sequences, whose module scope declares `ℕ`, `𝕀`, `ℤ` and their ASCII
aliases, every `.map` plan inside the module carried about twenty of those
keys. Each one cost a full lookup through the consuming frame's env chain,
which is deep inside the recursive `strict-partitions`.

Identifiers are now tested by Unicode letter or digit, and a term's metadata
keys stand for the term, as its readonly marker already did. Every reader of
those keys builds them from the variable it is operating on, so a body that
does not name the term cannot reach them.

`@A000793[^48]` (#19680) went from about 2.45 s to 2.25 s on a release build.
rakudo takes about 1.52 s on the same machine.
