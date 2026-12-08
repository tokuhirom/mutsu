# A package-less module's sub keeps its own `Style::Default`

Terminal::Table's files declare no package: `enum Style::Default is export`
and `class Style is export` live in `GLOBAL`, and `sub create-generator(@data, :$style = Style::Default::ASCII)`
reads the enum member. Called from a module that declares and exports a
`class Style` of its own (Getopt::Advance::Utils), the read failed with
`Could not find symbol '&ASCII' in 'GLOBAL::G::U::Style::Default'`. The
bareword resolver first rewrote a head that a binding renamed (a
`constant`-like alias), and the caller's import binding of its own `Style`
looked like one. That rewrite is now skipped when the head names a type
under which the name's own package exists, and the rewritten package does
not (#20523).
