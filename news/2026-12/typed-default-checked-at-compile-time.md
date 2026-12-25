# The value of `is default(...)` is checked while the program compiles

`my Int $x is default(...)` checked only a literal value against a built-in
type, and only when the declaration ran. Rakudo refuses every value that is
not of the declared type before any of the program runs, and so does mutsu now:

```raku
say "never printed";
my subset Even of Int where * %% 2;
my Even $x is default(3);
# Default value '3' will never bind to a variable of type Even
```

The message says `variable` instead of `parameter`, and the exception carries
it in `.what`.

A string that a role attribute's default `EVAL`s now finds the names declared
in the role's body, as one of a class does.
