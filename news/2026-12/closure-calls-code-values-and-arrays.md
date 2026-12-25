# Closures that use `self`, call code values or take arrays are cheaper to call

Calling a closure held in a variable no longer pays for a full call frame when
its body uses the enclosing method's `self` (`self.k`, `&!gen(...)`), calls a
code value with variables as arguments (`$f.($n, $_)`), or has plain `@x` or
`%x` parameters.
