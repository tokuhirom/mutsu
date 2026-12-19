# `.values`, `.kv` and `.pairs` on an expression's Hash alias its values

`for $obj.hash-attr.values { $_++ }` died with "Cannot resolve caller
postfix:<++>(Int:D)", and `for $o.h.kv -> $k, $v is rw { ... }` and
`for $o.h.pairs { .value++ }` did not write the attribute: the generic method
call handed a Hash that an expression produced a snapshot of its values,
while an Array got its element containers (ADR-0045). The view now hands out
the Hash's element containers too, as `%h.values` does on a variable and as
Rakudo does (#22596).

The three views on a plain Hash or Array an expression produced also skip the
generic probe chain (`vm_collection_view_lane`): a `for $t.children.values`
loop iteration went from about 28.5k to 24.2k instructions, and the Anton
Trie-creation fixture runs 0.65% fewer instructions.
