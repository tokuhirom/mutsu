# An explicit method suppresses the duplicate-accessor error

`has @.modes; has %.modes;` died with "Two or more attributes declared that
both want an accessor method 'modes'" even when the class declares its own
`method modes`. Rakudo raises that error only when it would have to generate
the accessor, so Opt::Handler, which declares exactly that, failed to load
(#21787). The check now skips names that a public method in the class body
already provides.
