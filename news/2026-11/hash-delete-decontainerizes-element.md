# Hash delete returns the removed value rather than its element container

Deleting a hash entry now reads through the entry's container before returning
the result. This applies to an entry bound with `:=`, one promoted to a cell by
`.values`, a multi-key slice, and a delete combined with `:v`, `:p`, or `:kv`.
The returned value no longer provides a write path to a variable formerly bound
to the deleted entry. Array deletion retains its existing container result,
matching Rakudo.
