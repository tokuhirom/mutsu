# Types that a class, role or module body imports

A `use` written inside the body of a class, a role or a module binds the
exported names there. The code of that body now takes an imported type for a
type, as it does for a `use` at the top of the file:

- `class C { use NativeCall; method m { Pointer[uint8] } }` died with "Unable to
  call postcircumfix [ uint8 ] with a type object". The same held for roles and
  for subs of a module. Released versions are not affected.
- A sub with `--> CArray` in a module that imports `CArray` in its body left the
  light call path: about 4 us more for each call.
