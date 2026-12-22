# `is required(...)` evaluates its reason

The reason given to `is required` is now evaluated at compile time, as rakudo evaluates a trait argument, instead of being kept as its source text: `has $.a is required("because of {WHY}")` names the constant's value in `X::Attribute::Required` and in `Attribute.required`, and a lexical that only gets its value at run time reads as empty there, as in rakudo.
