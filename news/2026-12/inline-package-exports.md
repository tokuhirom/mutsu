# An inline package exports what rakudo's does

- A method marked `is export` is exported out of every package around its
  class: `module M { class N { method m is export { 4 } } }; import M; m(M::N)`
  is `4`. Two exported routines of one name in a module are
  `X::Export::NameClash`, also when one of them is a method.
- A routine put into the export stash of a package that is written in the same
  file is imported: `module M { BEGIN { EXPORT::DEFAULT::<&f> := sub { 5 } } }`,
  and an `our sub` in `package EXPORT { package DEFAULT { } }`.
- An exported routine is visible outside its package only through an `import`.
  A call without one is refused when the program is compiled ("Undeclared
  routine"), where it used to fail when it ran.
