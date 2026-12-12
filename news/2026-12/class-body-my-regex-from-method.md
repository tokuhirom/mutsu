# A class body's `my regex` is reachable from its methods' regexes

A class body's `my regex digits` is the body's lexical `&digits`. A regex
literal in a method of the class — `/<digits>/` or `/<&digits>/` — calls it
in rakudo, but mutsu resolved the subrule in the package of the match, which
never reaches the class body's lexical, and died with "No such method
'digits'" (or matched nothing for `<&digits>`).

When the registry resolution finds no rule of the name, the subrule lookup now
consults the body-lexical rules of the package the executing routine was
written in (and its enclosing packages), as rakudo's lexical lookup does;
`<&digits>` takes the same route when no `&digits` is bound in the env. Only
lexical rules qualify: a package-scoped `regex digits` is a method, and a
method's regex literal still does not see it (#21432).
