# Calling an ordinary sub from a small numeric one is cheaper

A sub whose whole body mutsu compiles to typed code, such as
`sub twice($n) { helper($n) }`, looked `helper` up by name on every call
when `helper` itself could not be compiled that way. The routine found by the
first call is now remembered until something it depends on changes (a new
definition, a `.wrap`), and called directly.
