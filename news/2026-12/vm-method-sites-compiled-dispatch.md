# More VM-originated method calls use the compiled resolver

Several method calls that the VM makes on its own used to go by name through the
runtime dispatcher: a `push` on a receiver that is not a native Array, the text of a
died-with object (`.Str`, `.message`), a Hash or Bag subclass delegating to its
storage, a Range endpoint's `Bridge`, and a read-only method on a Positional
subclass's storage. They now go through the compiled method resolver. A `push` on a
shaped array raises `X::IllegalOnFixedDimensionArray` directly, and `+$range` on a
Range subclass no longer dispatches `Numeric` a second time after it failed. The
slow-path ratchet drops from 54 to 38 sites. Part of #20195.
