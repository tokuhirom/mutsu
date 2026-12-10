# A `my enum` key wins over a nested type of the same name

Inside a method of a class that declares `class Body`, a `my enum <Header
Body>` key now answers the bare name `Body`, in the method body and in every
closure written there, as rakudo resolves the name lexically. Before, the
nested-type lookup ran first and answered `P::Body`.

The compiler records the `my enum` names each closure, method and sub body
can see where it was written (`CompiledCode::enclosing_enum_key_syms`), so an
enum key the caller's env leaks into a module routine still does not shadow
the routine's own type (the Cro `Header` case).

HTTP::Request::Supply's `parse-http` keeps its parser state in such an enum
next to its `Body` class; its request parsing now runs.
