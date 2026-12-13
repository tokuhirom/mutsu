# Hyper operators and `deepmap` over a Buf keep the buffer type

Following #21517's hyper method calls, the other hyper forms over a `Buf`/`Blob`
now rebuild the result with the buffer's own type, as rakudo does, and answer a
`List` when the results do not fit a buffer (#21538):

- `-« Buf.new(1,2)` is `Buf.new(255,254)` (it was `(-1, -2)`);
- `Buf.new(1,2) »+» 1` and `1 «+« Buf.new(1,2)` are `Buf.new(2,3)` (they were an
  itemized `$(2, 3)`), and `Buf.new(1,2) »~» "a"` is `("1a", "2a")`;
- `Buf.new(1,2).deepmap(*+1)` is `Buf.new(2,3)`, and `nodemap` maps the
  elements into a List (`(2, 3)`; the sub form answered `(3,)` from the
  buffer's `.elems`).

The shared helpers are `buf_hyper_operand` / `buf_hyper_result` next to
#21517's `buf_from_hyper_results` (`src/value/value_buf/hyper.rs`).
