# A custom HOW `compose` sees the class's roles as not yet composed

A custom class HOW `compose` override (`BEGIN Foo.HOW does H`) that runs ahead
of its `callsame` already found every role's private method in
`.^private_method_table`, and `.^roles_to_compose` was always empty. In rakudo
the roles are composed inside the real `compose`, so at that point the table
holds only the class's own private methods and the roles are still queued.
AttrX::PrivateAccessor relies on this to report "provided by role" instead of
"already exists". mutsu flattens roles at registration, so while such a hook
runs ahead of its `callsame` (the window it already used to hide accessors),
role-provided private methods are now left out of the private method views
and `roles_to_compose` lists the class's own roles (#21187).
