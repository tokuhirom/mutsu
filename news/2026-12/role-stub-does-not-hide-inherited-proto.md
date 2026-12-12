# A role's stub no longer hides an inherited `proto method`

A class that composes a role requiring `method string (|) { ... }` and inherits
`proto method string {*}` from a parent (whose candidates are all
`string:sym<...>` methods) failed to compose with "Method 'string' must be
implemented by ... because it is required by roles". The MRO walk that finds an
inherited proto stops at a nearer plain method, and it counted the role's
composed stub as one. A role-composed stub is a requirement, not a method, so it
no longer overrides the parent's proto.

This brings CSS::Module, CSS::Properties, CSS::Stylesheet, CSS::TagSet and
CSS::Font::Resources back from `blocked_load` (#21423).
