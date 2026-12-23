# An imported class does not hide the packages under its short name

- With `use Rakuish::DSL` importing a class `JSON`, the full names
  `JSON::Fast::to-json` and `&JSON::Fast::to-json` mean the module `JSON::Fast`
  again. They were read as members of the class, so `use JSON::Fast` in a module
  loaded later imported nothing and the core `to-json` ran (#23391).
