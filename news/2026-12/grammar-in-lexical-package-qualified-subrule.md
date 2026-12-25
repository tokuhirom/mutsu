# A rule of a grammar in a `my` package can be called by its long name

`my module Out { our grammar In { token as { a+ } } }; "aaa" ~~ /<Out::In::as>/`
died with "No such method 'Out::In::as'": the rule lookup took `Out` as written,
while a lexical package is stored under its declaration's own name (#24243).
