# A custom attribute trait sees `is rw`

A custom attribute trait got an Attribute whose `.rw` was False even when the
attribute was declared `is rw`. A handler that branches on it took the
read-only path. Trait::Enum, for one, adds its writer methods only for an rw
attribute, so `$foo.foo-writeable(A)` had no candidate.

The Attribute a trait handler receives now carries `is rw`, so both the
handler and a role's `compose` see `.rw` True (#21641).
