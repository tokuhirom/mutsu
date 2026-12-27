# Rule parameters in quoted atoms, and when `is required` is checked

- A `"..."` atom reads the parameters of its rule: `token t($a) { "$a" }`
  matched nothing.
- `bless` checks `is required` attributes after BUILD, before the initializers
  and TWEAK, as `new` does.
- An initializer or a class's own TWEAK does not supply a required attribute,
  and a parent's TWEAK runs before the check of a child's attribute (#24871).
