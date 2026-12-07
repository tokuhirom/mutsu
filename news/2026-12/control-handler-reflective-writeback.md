# CONTROL handler writes reach the installing lexical

An `EVAL` assignment inside a `CONTROL` handler now updates the lexical that
was visible where the handler was installed. A warning raised inside a block
with a same-named `my` keeps that block's binding separate, even through
multiple nested blocks. Direct handler assignments follow the same rule.
#12529.
