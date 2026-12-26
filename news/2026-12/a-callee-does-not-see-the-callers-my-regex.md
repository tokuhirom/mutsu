# A called routine no longer sees its caller's `my regex`

The `my regex` of a routine or block was registered beside the rules of the file, so a `<g>` in any
routine called from there found it. It is now reached only by the regexes written in its scope
(#24596).

```raku
my regex g { b }
sub k { "ab" ~~ /<g>/ }
{ my regex g { a }; say k() }    # ｢b｣   (before: ｢a｣)

sub m { my regex h { a }; n() }
sub n { "a" ~~ /<h>/ }
m();                             # No such method 'h' for invocant of type 'Match'
```

As in Rakudo, `<h>` in a string interpolated as a pattern does not find such a rule either, nor does
a `<h>` written ahead of the declaration; `<&h>` finds the latter.
