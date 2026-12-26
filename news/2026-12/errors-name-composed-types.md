# Errors name a value's type with its roles

"No such method" and type check errors now name the type with the roles mixed
into it, as rakudo does: `(5 but R).foo` reports `Int+{R}` and not `Int`, and a
sub declared `is pure` is a `Sub+{is-pure}`. A failed `:=` to a typed variable
shows the value that the other variable holds (`got A (A.new)`), where it could
print `got Any (A<19>)` before.
