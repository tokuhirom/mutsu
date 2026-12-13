# An exported method beside a deferred import of the same name

With a warm precompilation cache, a class's `multi method bar is export`
registered its sub form while an imported `multi sub bar` (from a later
block's `use`) was still deferred, and a debug build stopped with an internal
error on the second run (#21652, `roast/S11-modules/export.t`). The deferred
family now registers first, as in source order, so the warm run behaves like
the cold one.
