# Block call results retain their variable name

Regression tests now cover `.VAR.name` on a block call that returns its
argument's container, including parenthesized calls and routine-local
variables. The behavior was restored by the earlier container identity work;
this closes #19967 with direct coverage of its remaining form.
