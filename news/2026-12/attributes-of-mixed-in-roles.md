# Attributes of a role mixed into a value that is no object

- `5 but R`, `"a" but R`, `[1, 2] but R`: a store to a typed attribute of `R`
  checks the declared type (`has Int $!w; $!w = 'q'` was accepted), and `cas`,
  `⚛$!w`, `$!w⚛++` and `$!w ⚛= v` work on the attribute. They started from an
  unset value and stored nowhere.
- A role whose body has lexicals of its own (`my $n`, or an attribute with a
  `where` block) and that is mixed into values of several types keeps what its
  methods write to its attributes. From the second type on, every write was
  lost at the end of the method.
- `$!w` in a method called on `Int but R` is refused, as on any type object.
