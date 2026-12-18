# A typed `my` no longer walks the env for a rebinding of its type name

A declaration typed with a user class, such as `my Point $p = $v`, asked
twice per execution whether an env binding renames the type name: once
for a lexical type of that spelling and once for a constant or alias
bound to another package. Both questions walked the env chain to a miss in
nearly every program (#22407). Two process-wide, one-way symbol latches now
answer "no" without the walk: one records that a lexical type storage key
of the spelling (`Point\0<id>`) was ever interned, and the other is the
existing foreign-binding latch (ADR-19638). Per declaration, a sub whose
body is `my C $z = $x; $z.a` costs 12,753 instead of 14,066 instructions,
and a `my Int` declaration 8,744 instead of 9,069 (callgrind, profiling
build).
