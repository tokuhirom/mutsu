# Ten distributions of the fez sweep pass again

- `for @lists -> @_ { … }` and `with $x -> %_ { … }` declare the variable for
  the block; the check for stray placeholders refused them (#23454, #23462).
- `T.^add_method('==', &[==])` with a multi routine calls the whole family. The
  method answered `Nil`, as the code object of a multi has no body of its own.
- An instance of an `is Version` class compares with `<`, `<=`, `>`, `>=`, `==`
  and `<=>` as the version it carries, without a `Real` method (#23459, #23460,
  #23461).
- A reduction ignores named arguments: `[+] 1, 2, k => 3` is 3 (#23456).
- `/ ^ <+:L +:N> $ /` is a character class, not a subrule called with arguments
  (#23455).
- A coercion to an enum (`E(Str) :$e`) leaves the type object `E` alone instead
  of answering a `Failure` (#23458).
- The key type of an attribute (`has %.h{Field}`) is read where the class is
  declared, so an instance made from another package accepts its keys (#23457).
- The `where` clause of a `proto` reads the scope that declares the `proto`
  (#23453).
