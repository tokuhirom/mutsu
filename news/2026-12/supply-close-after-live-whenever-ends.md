# A supply block's CLOSE runs when its live whenevers end it

`supply { whenever Supply.interval(0.02).head(2) { emit $_ }; CLOSE { ... } }`
tapped from a `react` never ran its `CLOSE` phaser: CLOSE ran only for a body
that opened no live subscription. It now runs once the block's live `whenever`
ends the supply, whether a `.head` limit runs out or a `done` in the inner
`whenever` body ends it (#21825).
