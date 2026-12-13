# An `is required` attribute bound by BUILD is initialized

`submethod BUILD(:$!api) { }` called without `:api` left `$!api` undefined,
and the post-BUILD `is required` check then died with "The attribute '$!api'
is required". rakudo treats an attribute BUILD bound or assigned as
initialized whatever it got; mutsu now reads BUILD's write record for the
check too, in both constructor paths. API::Discord's `t/endpoint.t` passes.
