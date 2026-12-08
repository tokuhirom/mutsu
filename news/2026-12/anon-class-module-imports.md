# An anonymous class's methods reach their module's imports

In a module that `use`s `My::U` (which exports `class Debug { our sub debug {...} }`),
a method of an anonymous class built inside a method, such as
`class :: { method h { Debug::debug("x") } }.new`, failed with
`Could not find symbol '&debug' in 'GLOBAL::Debug'` when called from the
program. The same call in a named class's method worked. The qualified call
resolved its head (`Debug`) only through the running frame's env, which an
anonymous class's method does not share with the module. It now also tries
the type the bare word `Debug` names there, which the running package
already resolves (#20519).

Getopt::Advance's parser installs such an anonymous result handler, so
`t/15-preparser.rakutest` died at its first parse.
