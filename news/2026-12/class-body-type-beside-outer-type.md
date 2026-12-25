# A method names the types of its own class

A method of a class or role that declares `my class In` in its body took `In` for
a type of the same name declared around the class. It is the class's own now, in
methods, closures, attribute defaults and signatures (#24295). A `my grammar` or
`my class` of a role also no longer replaces the outer one in regexes such as
`/<.In::rule>/`.
