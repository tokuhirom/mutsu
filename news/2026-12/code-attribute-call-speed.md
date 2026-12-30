# Calls through a code attribute are faster

`&!cb($x)`, a call of the closure or sub an object keeps in a `&!cb`
attribute, now takes the same short path as a call through a `&cb` variable.
