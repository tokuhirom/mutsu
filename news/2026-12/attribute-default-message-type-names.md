# "Can never assign default value" reports type names, as rakudo 2026.11

Rakudo 2026.11 reports an attribute initializer that can never satisfy its
constraint with both sides as type *names*: `got` and `expected` are Strs and
the message shows each as its `.raku` (`Can never assign default value "Str"
to attribute '$!n', it expects: "Int"`). mutsu still printed the older
`Str ("str") ... it expects: Int` shape with the value and the type object;
it now matches. An `is default(...)` value keeps the older shape, as in
rakudo.

A defined default computed at construction under `:U`
(`has Int:U $.n = f()`) is now the ordinary `X::TypeCheck::Assignment` rakudo
raises there, instead of the declaration-time error.
