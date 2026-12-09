# `&GLOBAL::Pkg::name` parses as a term

The parser read `&GLOBAL::...` as a chain of pseudo-packages, and it stopped at
the first ordinary package. So `&GLOBAL::Pkg::f` became `&GLOBAL::Pkg` followed
by a stray `::f`, which was reported as "Two terms in a row". This failed in
every expression position: `my $c = &GLOBAL::Pkg::f`, `&GLOBAL::Pkg::f()`,
`&GLOBAL::Pkg::f.defined`. Only the assignment form, which takes a different
parse path, worked. Any package path may now follow a pseudo-package before
the routine name, as in rakudo.
