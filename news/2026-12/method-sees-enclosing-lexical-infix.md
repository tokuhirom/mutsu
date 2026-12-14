# A method body sees an enclosing `my &infix:<op>`

After `my &infix:<+> := -> $a, $b { "custom" }`, a sub's `1 + 2` used the lexical operator, but a method's `1 + 2` still ran the core `+` (#22172). The method compiler did not inherit the enclosing scope's lexical operators, so it never compiled the expression as a call of the lexical `&infix:<+>`.

The method compiler now gets the enclosing `lexical_infix_ops`, and an operator binding it sees through `outer_code_var_names` counts as in scope. A method now uses the enclosing lexical operator, as in rakudo.
