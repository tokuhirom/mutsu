# The GC candidate buffer drops dead entries instead of pinning them

A program that embeds mutsu as a library and parses many files in one process
without running them grew by about 300 KB per parse, and never shrank. Parsing
700 files 1, 4 and 8 times peaked at 0.47, 1.11 and 1.92 GB. The same happens
to `--dump-ast`, `--dump-bytecode`, the analysis API behind the language
server, and any thread that drops `Gc` values without reaching a safepoint.

The cause was the cycle collector's candidate buffer. When a node loses a
reference but stays alive, the collector records a `Weak` handle to it as a
possible cycle root. Most such nodes die soon after, by plain reference
counting. Their entry is then no suspect any more, but the `Weak` keeps the
node's allocation alive, and only a collect empties the buffer. A collect runs
at VM safepoints, which a parse that executes nothing never reaches, so every
recorded node stayed allocated until the process ended.

A shard of the buffer that is full now drops its dead entries before the push
that would grow it, the same rule a requeue already applied. It then leaves room
for as many entries again as survived, so a shard is rescanned only after its
live count doubles, and a push stays amortized O(1). Live entries, their
`buffered` flags and the collector's trigger count are unchanged apart from
the dead entries leaving the count.

The three runs above now peak at 0.28, 0.32 and 0.35 GB; what is left grows
about 5 KB per parse, from allocations mutsu keeps on purpose. On 2,832 files
from roast, rakudo and ecosystem modules, the RakuAST a parse returns is
unchanged, both on one thread and with 8 threads parsing at once. The DESTROY
and GC tests pass under `MUTSU_GC_EVERY_CANDIDATE=8` as before.

Two other fixes were tried and dropped. Running a collect after each parse was
not safe while another thread was still parsing: with 8 threads it cleared
attributes of `RakuAST::Origin` nodes that were still in use. Pausing the
buffer while a non-executing parse runs worked, but it covered only that one
mode, and it relied on such a parse never building a cycle.

Pinned by the `gc_ptr` unit test
`a_full_shard_drops_dead_entries_before_it_grows`.
