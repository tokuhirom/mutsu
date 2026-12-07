# Clear type records within their owning frame

An untyped parameter or declaration now clears a type record only when the
running frame owns one. A same-named record in the caller belongs to the
caller's binding, so the callee no longer leaves a tombstone for it. Records
in the current frame and lexical captures retain their existing shadowing
behavior.
