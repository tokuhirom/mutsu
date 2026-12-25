# `is` traits on a `regex`, `token` or `rule` reach `trait_mod:<is>`

`my token r is zork { ... }` used to drop the trait. It now calls the program's
`trait_mod:<is>` with the Regex, once per declaration, for lexical regexes and
for the rules of a grammar or role. A trait nothing takes is refused while the
program compiles ("Can't use unknown trait 'is' -> 'zork' in regex
declaration"), as on Rakudo (#23411).
