# Kernel reads of a shared captured scalar take its published word

Once a second mutator thread exists, a captured cell publishes a
payload-free value (an `Int`, say) as an atomic word that readers take with
one load and no lock (ADR-8069). `deref_clone` tries that word first. The
loop kernel's captured-scalar read now does the same before its general read,
so `$sref` in `bench-threads`' reader loop costs one atomic load per
iteration. A single-threaded program never publishes, so it does not try.
`bench-threads` drops from 139.3M to 129.4M instructions (callgrind), and a
single-threaded captured read stays where it was (250 → 255).
