# A Pair's Scalar container no longer leaks through `.Hash` or hides from multi dispatch

Since #19770, a Pair built from `key => $var` holds `$var`'s own Scalar
container, as in raku. Two places did not expect a cell there. `Pair.Hash`
stored the cell itself as the new Hash's element, so `$pair.Hash<key> = 5`
wrote `$var`; it now copies the value out, as raku does. And multi dispatch,
when matching a destructuring sub-signature such as
`% ( :%func! ( :ident($)! where 'calc', :@expr! ) )`, did not look through the
cell for named parts while the binder did, so the candidate was skipped and a
later one won. CSS::Module's calc `type` multi hit exactly that, and
CSS::Properties' `t/calc.t` went from 4/4 to 0/4 (#19776); it is back to 4/4.
