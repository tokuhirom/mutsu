# A block that flattens its env no longer copies enclosing bindings into its frame

When a block body flattened the env (a constructor whose attribute defaults or
`BUILD` run code, or a full method dispatch), the block's exit treated every
binding of the flattened env as one of the block's writes and copied it into the
enclosing frame. A flatten merges every enclosing tier, so a caller's container
that was only visible through a capture or a caller's tier landed in the frame
as if it were the frame's own. In DOM::Tiny's grammar action, a caller's `:$xml`
cell sat beside the action's own `my $xml` slot, which tripped the ADR-0097 §15
env/slot invariant assertion on a debug build. A later slow read could have
adopted the caller's cell into the slot.

The flattened env already carries a log of the collapsed tier's writes, so the
block's exit now copies only the names that log says the block wrote (#22018).
