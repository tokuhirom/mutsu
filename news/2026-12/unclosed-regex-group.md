# A regex group that is never closed is an error

`/a[b/` parsed as if the `]` were there; it now dies with
`X::Comp::FailGoal`, as `/a(b/` does (which was `X::Comp::Group` with a
message of our own). The messages for other brackets and quotes left open show
the line they start on again, and `q{abc` and `%h<a` report their position.
