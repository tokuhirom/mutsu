# `.VAR.name` on a call that returns a container names the caller's variable

An `is raw` routine that returns its raw parameter hands back the caller's own container: `r($q).VAR.^name` is `Scalar`. But `r($q).VAR.name` died with "No such method 'name' for invocant of type 'Int'". The `.VAR` of a call result is a reflected cell, which has no `.name` row of its own, so the call went on to the decontainerized value.

`.name` on a reflected cell now answers the declared name of the variable the cell belongs to (`$q`), as `$q.VAR.name` does (#19967). A block returning `$_` (`{ $_ }($q).VAR.name`) still needs the block's `$_` to bind the caller's own container, which is #17134's work.
