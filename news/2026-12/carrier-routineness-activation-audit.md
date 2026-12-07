# Retire the obsolete owned-block carrier classification

Owned closures now execute their definition-site bytecode, so the block-value
carrier no longer recompiles their bodies. The carrier's separate return
classification, its cache-key entry and its origin import path have been
removed. EVAL units retain their context rule, and ad-hoc fallback fragments
retain their live-frame classification. A regex literal now carries
its definition-site routine context beside its captured package, so its
embedded code returns toward the scope where the literal was written. The
audit also found that regex code discarded non-local `return` signals; these
now unwind through the match entry point like exceptions do.
