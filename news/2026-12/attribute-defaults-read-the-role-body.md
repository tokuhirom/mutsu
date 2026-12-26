# The default of a role's attribute finds the role body's types and variables

`role R { my $q = 7; has $.n = $q }` lost `$q` when the role was mixed into a
value inside a routine or an `EVAL` and then again after it: `.n` was `Any`.
With an attribute typed by a `my subset` or `my class` of the body the second
mixin died with `Undeclared routine: … used at line 1`. The body's lexicals are
now read from where the role keeps them, also for a role with arguments. PDF's
`t/01-readme.t` passes with it
([#24455](https://github.com/tokuhirom/mutsu/issues/24455)).
