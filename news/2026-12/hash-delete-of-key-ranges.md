# `%h{'a'..'c'}:delete` deletes the keys

A range of keys with `:delete` returned one missing value and left the hash as it
was. It now deletes each key of the range and returns their values. On a hash
with typed keys (`my %h{Int}`), `:delete` beside `:k`, `:v`, `:kv` or `:p` also
returned the right answer without deleting anything, and `%h{*}:kv` was empty.

Combinations of subscript adverbs (`:exists:kv($x)`, `:!k:!v`) follow Rakudo, both
in what they answer and in which ones are refused.
