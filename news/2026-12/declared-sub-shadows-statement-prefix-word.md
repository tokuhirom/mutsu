# A routine named like a statement prefix is called where no whitespace follows

With `sub eager { ... }` in scope, `say(eager)` was a parse error, because the word was always
taken as the `eager` statement prefix. As for a sigilless term of that name, a declared routine now
wins where no whitespace follows the word, as in rakudo.
