# A named `token` can be a term

`my $r = token x { a }` keeps the name of the regex (`$r.name` is `x`), accepts
an extended name such as `x:sym<a>`, and in a class or grammar also adds the
method `x`, as the statement does. Outside every class such a rule goes
nowhere: `<x>` no longer finds a `token x { }` of the mainline that is not
declared with `my` or `our`.
