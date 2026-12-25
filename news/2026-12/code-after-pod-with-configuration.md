# A Pod block with a configuration no longer hides the code after it

A block such as `=begin pod :foo<a>` made mutsu overlook the rest of the file
when it decided which built-in definitions a program needs, so `$=data` after
one was `Any`. A statement that starts with a RakuDoc variable that does not
exist (`@=data`, `$=foo`) is now refused with Rakudo's message (#24238).
