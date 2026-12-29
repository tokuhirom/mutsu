# Attribute defaults belong to their class, and roles mixed into a value keep theirs

`is default(...)` of an attribute was remembered under the attribute's name
alone, so `$!n = Nil` in one class could give the default another class declared
for its own `$!n`. It is now looked up for the class or role that declares the
attribute, also for an inherited attribute (`$derived.w = Nil`).

A role mixed into a value that is no object (`5 but R`) now behaves as in
Rakudo in more places:

- `is default(...)` works, for scalars and for the elements of arrays and hashes;
- `is required` is enforced when the role is mixed in, for objects too;
- `.clone` of a `List` with a role gets attributes of its own, and takes
  `.clone(attr => value)`;
- on a type object (`Int but R`) neither `$!x` nor an accessor answers, and the
  initializers do not run.
