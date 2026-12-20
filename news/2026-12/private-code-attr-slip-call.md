# Faster `&!f(|@args)` calls

Calling a code attribute with a slipped argument list, as Math::NIntegrate
does for every integrand evaluation (`$!value = &!function(|@args)`), did two
avoidable pieces of work. The spread of `|@args` grew its argument vector item
by item and always built a parallel list of argument source names, though a
slipped item never has one; it now sizes the vector once and builds the names
only when a plain argument carries one. And the call read the `&!function`
attribute a second time after already having it. The call went from about
13,100 to 10,800 instructions.
