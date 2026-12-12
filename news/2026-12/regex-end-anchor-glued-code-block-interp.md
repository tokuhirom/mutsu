# `$` glued to a code block in an interpolated regex is an anchor

A pattern interpolated at run time (`<$p>` with `$p = q[a${ 1 }]`) never
matched: the interpolation pass read `${ 1 }` as a braced variable named
` 1 `, found nothing bound, and spliced in an always-failing `<!>`. Raku has
no `${...}` variable form. A braced bare identifier (`${x}`) is still rejected
as the obsolete Perl 5 syntax, and anything else after `${` is now the
end-of-string anchor followed by a code block. The structural parser's two
"`$` starts a variable" tests no longer count `{` either. Router::Boost, which
ends every route of its generated pattern with `${ $LEAF-IDX = N; ... }`,
now passes all three of its test files (#21408).
