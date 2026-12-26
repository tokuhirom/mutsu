# Constructors check what each kind of attribute takes

- `has @.a[2]` keeps its shape through `.bless`, `.clone(a => 7)` and
  `submethod BUILD(:@!a)`; `.clone` of a typed `@.a` or `%.a` keeps and checks the
  element type.
- `my $l = (1, 2); my @a[2] = $l` fills the shaped array with the elements of the
  list, as an assignment to a shaped array does in Rakudo.
- `%.a` given a type object, an object that is no list, or a `Callable` throws, and
  so does `my %h = $object`. The value used to be stored as it was, or as a key.
- `has &.a` refuses a value that is not `Callable`.
- `is required` holds for `@.a` and `%.a` with `.bless` and beside a `BUILD` that
  does not set them.
- `.clone(a => 7)` no longer changes a private `has $!a is built`.
