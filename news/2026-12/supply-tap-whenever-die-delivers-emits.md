# A supply tap delivers a dying whenever's emits before its quit

Tapping a `supply { }` block whose `whenever` over a cold source (such as
`Supply.from-list`) emitted values and then died used to lose those values:
`.tap` ran its `quit` handler at once and returned. The die is now recorded and
reported by the tap's common end path, so the values emitted before it reach the
tap first, the block's `CLOSE` phasers run, and then the `quit` is delivered — the
order rakudo uses (#20888).
