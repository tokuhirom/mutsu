# Grammars with `:ignoremark` proto candidates parse faster

A call of a proto whose candidates begin with `:m` (`token n:sym<two> {:m 'doi'
| 'două' }`), the form of the grammars in Lingua::NumericWordForms, now runs in
the match that makes the call. Before, every such call started a match of its
own.

Such a candidate can now also call its own proto. `'((á))'` did not match with
`token e:sym<paren> {:m '(' <e> ')' }`.

The first parse with a new grammar, or with a new `but` composition of one, no
longer compares the name of every token in the program as text.
