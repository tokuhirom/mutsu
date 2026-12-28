# A package has one Stash identity

`Shelf.WHO =:= Shelf::` now returns `True`. The two lookups also agree
on `.WHICH` across worker threads and after a symbol is added. Separately
constructed stashes and clones keep their own identities (#23516).
