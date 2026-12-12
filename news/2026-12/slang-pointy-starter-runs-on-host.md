# A slang's `pointy-block-starter` token runs on the slang host

Slang::Lambda opens a pointy block with `λ` by overriding the grammar's `pointy-block-starter`
token. mutsu used to read that token's source as a list of quoted literals and register each one,
so it refused a token written any other way.

The token is now a lexeme hook, like `sigilless-variable` (ADR-15762 slice 5). Where the parser
looks for a pointy block and the text does not start with the built-in `->` or `<->`, the slang host
runs the real token and reports where its match ends. A prefilter built from the token's first
characters, available when the token is an alternation of literals, keeps the host from being asked
anywhere else. A unit without a slang does the same single registry check as before.
`parse_pointy_starters` and the starter registry are gone.

While doing this, a latent prefilter bug turned up and is fixed. The prefilter took the first
branch's literal of a top-level alternation (`'->' | 'λ'`) as a prefix every match must start with,
which hid every other branch from the host.
