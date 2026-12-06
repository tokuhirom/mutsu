# Ecosystem sweep resolves META6 provides paths

The ecosystem parity sweep now exposes each distribution's META6 `provides`
paths through a temporary module-layout overlay. Both Rakudo and mutsu receive
the same `-I` list, including overlays for dependencies, while the source
distributions and shared extraction cache remain untouched. This lets tests
whose modules use nonstandard file paths contribute to the baseline instead of
being mislabeled `no_baseline` (#20334).
