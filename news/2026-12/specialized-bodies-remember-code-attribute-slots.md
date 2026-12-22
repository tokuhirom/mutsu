# Specialized bodies remember where a `&!attr` closure lives

A specialized method body that calls a closure held in a private attribute
(`&!integrand($x)`, as Math::NIntegrate's rules do) used to look the
attribute up by name on every call. That walked the receiver's mixin layers
and the attribute's owner, about 2,100 instructions each time. The body now
remembers the attribute's slot for the receiver's class layout and reads the
slot directly (about 190 instructions). It remembers a slot only when the
attribute sits in the receiver's own attribute cell, not in a role's cell,
and only for that exact layout. The trapezoid fixture drops another 5%.
