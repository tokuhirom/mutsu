# A body's `my token` is seen only by that body's rules

A `my token` declared in a grammar, class or role body is a lexical of that
body. mutsu let every rule of a grammar reach it, including the rules of other
roles composed into the same grammar, and also let `<.name>` call it. Now only
the rules of the declaring body reach it, and `<.name>` is always a method call,
as in rakudo. Grammar::HTTP parses again: its RFC 5322 role's private
`my token comment` no longer replaces the `comment` rule that the HTTP roles
call (#22244).
