# Same-named `multi` families of two modules

A module's `&name` names the module's own `multi` family even when it is called from a block that imported another module's family of that name. Two such imports in one scope form one family, so a call that both modules' candidates accept is ambiguous. A `multi` that a block declares next to its `use` joins the imported family for the module's own calls too, as it already did at file level.
