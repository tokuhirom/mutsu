# `does Backend` no longer picks the module's own `Backend::` namespace

In `unit module M`, the compiler spells a class's parent `Backend` as
`M::Backend` and the runtime falls back to the bare name when that is not a
type. But `class Backend::Q does Backend` itself vivifies the namespace
`M::Backend`, and when the class registered at run time (as it does once the
unit has a `my constant`) that namespace answered the lookup, so the class
died with "Invalid typename 'M::Backend'". A qualified parent that names only
such a namespace now falls through to the imported role. Rakuish's
`Rakuish::Chart` and its QuickCharts backend load (#22496).
