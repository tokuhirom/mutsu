# A private call through a class-body constant alias works again

`class Selector { constant SUS = CLDR::SimpleUnitSet; method m { $!parent!SUS::names } }`
inside a module died with "Cannot call private method 'names' on package SUS".
Since #21956 a class body's constant is that class's own static and no longer
stays bound in the enclosing env, but the owner lookup of a qualified private
call only probed the env. It now also reads the alias from the class's
statics (and the `our` store). Intl::CLDR's `t/01-spot-check.rakutest` is
green again.
