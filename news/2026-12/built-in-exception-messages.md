# Built-in exceptions that a program makes itself read as in Rakudo

- Attributes that Rakudo requires are required: `X::Assignment::RO.new` and
  `X::Enum::NoValue.new(type => E)` throw `X::Attribute::Required`.
- `.message` works on a type object when the text needs no attribute
  (`X::ParametricConstant.message`).
- `X::Parameter::InvalidConcreteness`, `X::TypeCheck::Argument`,
  `X::TypeCheck::Binding::Parameter`, `X::Syntax::Number::LiteralType` and seven
  more classes had no message at all.
- More than twenty messages now use every attribute they are given, such as the
  `postfix` of `X::Redeclaration`, the `invocant` of `X::Method::NotFound` and
  the `what` of `X::Cannot::Lazy`. A list is called `List` in them, not `Array`.
- `got` and `expected` of an `X::TypeCheck` are `Nil` when they were not given,
  and `Nil` stays `Nil`.
- `.gist` of an exception without a message says
  `Unthrown X::IO::Mkdir with no message`.
