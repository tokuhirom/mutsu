A `my $.name = ...` declaration inside a method now initializes a class-scoped
accessor when the method runs, even when the class also has a `has $.name`
attribute. The private `$!name` still refers to the instance attribute. (#20790)
