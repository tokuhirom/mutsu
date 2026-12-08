# Traits on a list declaration: `our (%a, %b) is export`

A list declaration accepted only `is default(...)` after its parentheses, so
`our (%typeClass, %typeOrigin, %object-type-manifest) is export;` in
GLib::Raw::Definitions failed with "Two terms in a row" and nothing in the
GLib family loaded (GLib, GIO, JSON::GLib, ...). The group now takes
`is export`, `is export(:TAGS)` and `is dynamic`, applied to every declared
variable (#20473); `is export` on a `my`/`state` group is refused as on a
single declaration.

Two neighbours of the same path were fixed with it: a bare `our ($x, $y);`
declared lexicals instead of package variables (`$P::x` read `Any`), and the
importer's static export scan did not look inside the scopeless block a list
declaration expands to, so an exported group's names were undeclared in the
importing file.
