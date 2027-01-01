# A write through a closure is checked against the right class's attribute

When a class and its parent both declare `$!v` with different types, a closure such as `-> { $!v ~= "z"; $!v }` worked on its first call and was refused from the second one, because the attribute's container had taken the type of the other class. The type, `where` clause and default now come from the class the closure is written in, and an untyped `$!v` no longer picks up those of a parent. A closure from a role's method, called by a method of a child class with a `$!v` of its own, also uses the role's attribute now.
