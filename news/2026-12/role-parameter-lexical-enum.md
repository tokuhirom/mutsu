An enum constraint on a role parameter now keeps the identity of the
`my enum` visible where the role was declared. This lets a class in
another module compose `Native::Packing[Vax]`, as PDF::Font::Loader::CSS
does through PDF::Font::Loader (#25386).
