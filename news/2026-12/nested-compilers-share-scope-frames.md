# Nested compilers share the enclosing scope frames instead of copying them

Every closure and routine body is compiled by a nested compiler. That compiler
used to start with a deep copy of every enclosing scope frame, plus a copy of
every name those frames declare. A module with a few hundred top-level names
and a thousand closures therefore spent most of its compile time hashing and
cloning the same strings. Math::Sequences::Integer is compiled on every load
because only its AST is cached.

Now the frames are shared (`Rc<ScopeFrame>`). A frame is copied only if its
compiler writes to it while a nested compiler still holds it. The enclosing
names are a layered set, `EnclosingNames`, that asks the shared frames instead
of holding their names.

`strict-partitions(38)` with `Math::Sequences::Integer` loaded went from 2.155G
to 1.797G instructions (-17%). Loading the module went from 1.32G to 0.96G
instructions. `inherit_enclosing_scopes` went from 257M to 28M (#19680).
