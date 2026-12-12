# A slang's `identifier` / `name` tokens run on the slang host

Slangify's Piersing fixture overrides the grammar's `identifier` and `name` tokens so that a
routine name may end in `?` or `!` (`sub pass?(|c) { ... }`, called as `pass? 'ok'`). mutsu used to
map either override to a parser mode flag, `ident_trailing_punct`, which appended one trailing `?`
or `!` to a name. Any other token body was read as the same flag, so the slang's real token never
ran.

Both tokens are now lexeme hooks, like `sigilless-variable` and `pointy-block-starter`
(ADR-15762 slice 5). Where the parser reads a routine declaration's name or a bareword term, it asks
the slang host where the slang's token ends there. When that end is past the name the parser read,
the name is extended to it. A slang overriding only `identifier` lengthens declaration names too,
because rakudo's `name` calls `<identifier>`. The host's base grammar gained rakudo's `apostrophe`
and `morename` tokens, which Piersing's bodies call.

The flag is gone, and so is its guard against eating one `?` of a glued `??`. Rakudo has no such
guard: under the slang it reads `cond??a!!2` as the name `cond?`, as mutsu now does.

A unit with no such slang asks the host nothing. The Piersing suite asks it 20 times.
