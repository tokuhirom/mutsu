# Attributes with an extended name (`has $.b:<x>`, `my Str $.box:<│>`)

An attribute or class-level `$.` variable whose name is an extended identifier
did not parse, nor did its accessor call: App::Platform::Output declares
`my Str $.box:<│> = '│';` (and `$.box:<├>`, `$.box:<└─>`, ...), so no
App::Platform module loaded. The `has` and class-level `my $.` declarations
now read the name's key-less colonpairs as a lexical declaration does, and a
method call takes a colonpair glued to the method name as part of the name
(`.b:<x>`), not as a colon argument list (#20465).
