# Rules take any named argument, and `%_` holds the ones they do not declare

A `token`, `rule` or `regex` is a method, so a call may pass it names that its
signature does not declare: `<part(:stray)>`. mutsu refused such a call when
the rule had a signature. The rule's code now reads those names in `%_`, which
was the text being matched before.

A rule that is passed more positional arguments than it takes is an error even
when it has no signature, and the message counts the invocant as Rakudo's does.
