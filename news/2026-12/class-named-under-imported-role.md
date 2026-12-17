# A class named under an imported role's name is found again

In `unit module M`, `class Backend::Gnuplot does Backend` (with `Backend` a
role another module exports) declares `M::Backend::Gnuplot`, as in Rakudo. A
later `Backend::Gnuplot.new` in that module rewrote the head through the
imported role and looked for `Gnuplot` inside the role's package, dying with
"Could not find symbol '&Gnuplot'". The bare word now also checks the class
the current package declared under that spelling. Rakuish's Gnuplot, Plotext
and Py chart backends load again (#22448).
