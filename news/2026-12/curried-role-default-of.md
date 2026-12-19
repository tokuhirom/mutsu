# `.of` on a variable typed with a curried role

`my Positional[Int] $t; say $t.of` died with "No such method 'of' for
invocant of type 'Positional'". The variable's default is the curried role
value, while the `of`/`keyof` rows only found a type object by its name. They
now also answer a curried role, from its arguments themselves, so `$t.of` is
`(Int)`, `Associative[Int,Str]`'s `.keyof` is `(Str)`, and a lexical class
argument stays that class (#22725).
