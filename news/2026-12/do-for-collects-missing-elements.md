# Elements that do not exist yet read as undefined wherever a collected list goes

`my %h = x => 1; my $l = (do for <x y> { %h{$_} })` keeps the second element
connected to `%h<y>`. `$l>>.defined`, `$l >>~>> "a"`, `sprintf`, `%($l)` and
`Z` now read it as an undefined value, with the usual warning, instead of the
text `(Any)`.

A slurpy parameter (`*@r`, `+@r`) copies such an element: `@r[0]++` in the
routine no longer creates the entry in the caller's hash. `sprintf` reads the
missing elements of any list the same way.
