# `try { return f() }` stays in a compiled body

A method that returns from inside a `try` left its compiled body at the `try` on
every call. The `return` now ends the method there. The same goes for a
class-scoped accessor (`my $.label`) read on the type object, or passed as a
named argument (`T.new(key => self.label)`).
