# `my %x := $o.hash` calls a user-defined `hash` method

The parser rewrites `my %h := %$m` to bind the hash variable behind `$m`
directly, so the bind shares the container instead of copying it. The
rewrite also matched a written `$o.hash` method call, so a class with its own
`method hash` was bypassed and the bind died with "Type check failed in
binding; expected Associative but got H" (#22157).

The rewrite now applies only to the `%$m` contextualizer spelling. A written
`.hash` call is an ordinary method call.
