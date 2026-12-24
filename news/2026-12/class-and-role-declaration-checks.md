# Classes and roles refuse what Rakudo refuses, and keep attributes apart

A run of the RakuLaws suite found differences in how classes and roles are
declared (#23519, #23534). Fixed:

- Two `method m` or two `has $.x` in one body are refused
  (`X::Method::Duplicate` for methods).
- `$!x` outside a class is refused at compile time and names the variable.
  Inside a method called on the type object, `$!a++` and the like die with
  "Cannot look up attributes in a A type object".
- A child class that declares an attribute its parent also has now keeps two
  attributes. `$b.A::w = 5` stores into the one of `A`, and `$!w` and the
  accessor of the child no longer go out of step.
- `::?CLASS` in an attribute's default is the class that declares the
  attribute, not the subclass being built.
- `my Frog $f` works in a method of a `my class` that declares `Frog`.
- `my Str:Dx $a` and `role A:U { }` are refused.
- A private method no longer satisfies a required method of a role. An unknown
  role is `X::InvalidType` or `X::Inheritance::UnknownParent`, and a stubbed
  role says which call failed.
- `.WALK` answers a `List`, and takes `:!methods` and `:!submethods`.
  `Int.^parents(:tree)` includes `Cool`. A subclass of `Hash` answers `.of`.
