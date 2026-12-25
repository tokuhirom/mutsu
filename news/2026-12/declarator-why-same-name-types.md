# `.WHY` tells same-named types of sibling blocks apart

`my class K` in one block and `my class K` in the next shared their `#|` and `#=` comments, because the
comments were looked up by name. The types of a unit, and their attributes, are now matched by which
declaration they are (#23631). `.WHY` also answers the very block that is in `$=pod`.

Pod block objects changed with it (#23732): `Pod::Block::Input` and `Pod::Block::Output` are classes that
can be made and shown with `.raku`, `.raku` and `.contents` of a declarator block have Rakudo's shape, and
`.gist` of a Pod block prints as Rakudo's does.
