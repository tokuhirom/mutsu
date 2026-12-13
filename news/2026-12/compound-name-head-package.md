# The head of a compound class name is a package, not a string

Rakudo vivifies the head of a compound name as a package: after
`class B::C {}`, `B` is the package `B` (`B.^name` is `B`, its HOW is
`PackageHOW`). mutsu answered the bare word's string in two cases (#21601):

- a one-letter head (`B`), whose resolution took the single-character
  bare-word branch, which never consulted the GLOBAL stash the longer names
  find the package in;
- any head a loaded module declared (`use A::V; A`), which the GLOBAL stash
  leaves out because rakudo installs a module's packages in the importing
  scope.

Both now resolve to the package.
