# Eleven REA dists load and pass again

- A unit may end with a `my package EXPORT::DEFAULT { ... }` (Finance::GDAX::API,
  Libui, Music::Engine, Net::OSC, OpenAPI::Model).
- Constants of one name in two routines are two constants (NCurses).
- `.flat` flattens a cross or zip of a `.map` or `.flat` that is an element of
  its list (Lingua::EN::Numbers::Cardinal).
- `BIND-KEY` and `BIND-POS` on the Hash or Array in a scalar bind the element
  and leave the scalar alone (Slippy::Semilist).
- A typed array that a hash's element holds binds a `Str :@foo` of a `multi`
  (Getopt::Long).
- An imported `constant T = long` is the type of `has T ($.x, $.y)` (HarfBuzz).
- `$*LANG` is defined while the program is compiled, for a trait handler among
  others (Trait::Traced).
- The keys of an enum declared in a `do { ... }` end with the block, and no
  longer hide an imported class of such a name (Libui).
- A method after a regex with a code block no longer draws the "Useless
  declaration of a has-scoped method in the mainline" warning in a `unit class`.
- `my method m() { ... }(1)` works as a statement.
